/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Kim Morrison
-/
import DocGen4.DB
import DocGen4.Load
import DocGen4.LocalRoots
import DocGen4.LinkHovers

/-!
# External Modules

With interproject linking enabled (`DOCGEN_LOCAL_MODULE_ROOTS`), pages are generated only for the
project's own modules, and references to declarations in other modules link to the dependency
documentation site through its `/find` resolver. Such a link needs to know only that the name is an
external declaration, so running the full per-module analysis (`single`) on every external module is
wasted work, and for a project built on Mathlib it dominates the build.

Instead, Lake skips the analysis of external modules, and `recordExternals` loads the environment of
the root modules once and records every external module, its imports, and a name-only `name_info`
row for each of its documentable declarations and for the recursors of its inductive types. Projection
functions also get their docstring, because a local structure extending an external one shows the
docstrings of its inherited fields, and the module's tactics are recorded in full, because the
tactics page lists every tactic available to the project.
-/

namespace DocGen4

open Lean Meta DB

/-- The information recorded for one external declaration. -/
structure ExternalDecl where
  name : Name
  declarationRange : DeclarationRange
  /-- The docstring, recorded only for projection functions. -/
  doc? : Option String
  /--
  The signature as plain text, recorded only with `DOCGEN_LINK_HOVERS=inline` or `table`, for the
  hover titles of links to the declaration.
  -/
  signature? : Option String := none

/-- What is recorded about the external modules, indexed like `env.header.moduleNames`. -/
structure ExternalInfo where
  decls : Array (Array ExternalDecl)
  tactics : Array (Array (Process.TacticInfo Process.MarkdownDocstring))

/--
The recursors that a full analysis links to an inductive type (see `saveRecursors` in
`updateModuleDb`), so that references to them keep linking to themselves.
-/
def recursorNames (env : Environment) (indName : Name) : Array Name := Id.run do
  let mut names := #[mkRecName indName]
  for auxName in [mkCasesOnName indName, mkRecOnName indName, mkBRecOnName indName] do
    if env.contains auxName then
      names := names.push auxName
  if indName == `Eq || indName == `HEq then
    names := names ++ #[indName ++ `ndrec, indName ++ `ndrecOn]
  return names

/--
The signature of a declaration as plain text, as in the hover titles of Verso docstring references.
Returns `none` if it can't be pretty-printed.
-/
def signatureString? (name : Name) : MetaM (Option String) := do
  try
    return some (toString (← PrettyPrinter.ppSignature name).fmt)
  catch _ =>
    return none

/--
Collects the declarations and tactics of the modules satisfying `isExternal`. With `signatures`, the
signature of each declaration is recorded too.
-/
def collectExternals (isExternal : Name → Bool) (signatures : Bool := false) : MetaM ExternalInfo := do
  let env ← getEnv
  -- Arrays indexed by module rather than a map to arrays: `Array.modify` updates the inner array in
  -- place, whereas updating a map's value copies it, which is quadratic for a large module.
  let mut decls : Array (Array ExternalDecl) := .replicate env.header.moduleNames.size #[]
  for (name, cinfo) in env.constants do
    let some modIdx := env.getModuleIdxFor? name | continue
    let mod := env.header.moduleNames[modIdx]!
    if !isExternal mod || isPrivateName name then continue
    if ← Process.DocInfo.isBlackListed name then continue
    let some ranges ← findDeclarationRanges? name | continue
    let doc? ← if ← Process.DocInfo.isProjFn name then findDocString? env name else pure none
    let signature? ← if signatures then signatureString? name else pure none
    let mut new := #[{ name, declarationRange := ranges.range, doc?, signature? : ExternalDecl }]
    if cinfo matches .inductInfo _ then
      new := new ++ (recursorNames env name).map ({ name := ·, declarationRange := ranges.range, doc? := none })
    decls := decls.modify modIdx (· ++ new)
  let mut tactics := .replicate env.header.moduleNames.size #[]
  for doc in ← Elab.Tactic.Doc.allTacticDocs do
    let some modIdx := env.getModuleIdxFor? doc.internalName | continue
    let mod := env.header.moduleNames[modIdx]!
    if !isExternal mod then continue
    -- `findDocString?` already renders a tactic's extensions into `docString`, so, unlike
    -- `collectTactics`, do not append `extensionDocs` again. Since the environment is the whole
    -- project's, these are all the extensions the project sees, which can be more than the
    -- defining module had in scope.
    let info : Process.TacticInfo Process.MarkdownDocstring := {
      doc with
      -- `findDocString?` returns `none` for a tactic without a docstring of its own, even when it
      -- has extensions, so those are appended here.
      docString := doc.docString.getD
        ("This tactic has no documentation." ++ "\n\n".intercalate ("" :: doc.extensionDocs.toList))
      tags := doc.tags.toArray
      definingModule := mod
    }
    tactics := tactics.modify modIdx (·.push info)
  return { decls, tactics }

/-- Deletes a file if it exists. -/
private def removeFileIfExists (path : System.FilePath) : IO Unit := do
  if ← path.pathExists then
    IO.FS.removeFile path

/--
Deletes what Lake and `fromDb` produced for a module documented locally: its Lake marker, its search
and backreference data (which `fromDb` reads back for every module on disk), and its page (which the
navigation bar lists if it is on disk).
-/
private def removeLocalOutputs (buildDir : System.FilePath) (mod : Name) : IO Unit := do
  let dataDir := buildDir / "doc-data"
  removeFileIfExists (dataDir / s!"{mod}.doc")
  removeFileIfExists (dataDir / s!"declaration-data-{mod}.bmp")
  removeFileIfExists (dataDir / s!"backrefs-{mod}.json")
  removeFileIfExists (modToFilePath (buildDir / "doc") mod "html")

/--
Records the external modules in the environment of `roots`, and their declarations, in the database.
Each external module is replaced as a whole, so rerunning this after a dependency changes leaves no
stale entries for the modules that remain. Whatever was produced for them as local modules is
deleted, since it was replaced: if a module became local again, Lake must analyze it afresh.

When `srcDirs?` gives the source directories of the local libraries, local modules in the database
whose source file is in none of them any more, such as a module removed from the project, are deleted
too, together with their markers, their search and backreference data, and their pages. (Lean core
modules have no source there, and are never deleted this way.) A database kept between
incremental builds would otherwise go on offering their names for linking, their tactics to the
tactics page, and their declarations to the search index.
-/
def recordExternals (values : DocstringValues) (roots localRoots : Array Name)
    (srcDirs? : Option (Array System.FilePath)) (buildDir : System.FilePath) (dbFile : String) :
    IO Unit := do
  initSearchPath (← findSysroot)
  let env ← envOfImports roots
  let isExternal := isExternalModule localRoots
  let config := {
    maxHeartbeats := 0,
    options := Options.empty,
    fileName := default,
    fileMap := default,
  }
  let signatures := (← linkHoverMode).writesSignatures
  let info ← Prod.fst <$> (collectExternals isExternal signatures).toIO config { env := env } {} {}
  let dataDir := buildDir / "doc-data"
  let coreRoots := [`Init, `Std, `Lake, `Lean]
  let db ← ensureWriteDb values (buildDir / dbFile)
  db.sqlite.transaction (mode := .immediate) do
    if let some srcDirs := srcDirs? then
      let stmt ← db.sqlite.prepare "SELECT name FROM modules"
      let mut removed := #[]
      while ← stmt.step do
        let mod := (← stmt.columnText 0).toName
        if !isExternal mod && !coreRoots.contains mod.getRoot then
          if !(← srcDirs.anyM fun dir => (modToFilePath dir mod "lean").pathExists) then
            removed := removed.push mod
      stmt.reset
      for mod in removed do
        db.deleteModule mod.toString
        -- The marker too: if the module came back unchanged, Lake would otherwise consider it
        -- documented.
        removeLocalOutputs buildDir mod
    for component in coreRoots do
      if isExternal component then
        removeFileIfExists (dataDir / s!"core-{component}.doc")
    for h : i in 0...env.header.moduleNames.size do
      let mod := env.header.moduleNames[i]
      if !isExternal mod then continue
      let modStr := mod.toString
      db.deleteModule modStr
      removeLocalOutputs buildDir mod
      db.saveModule modStr none
      for imported in env.header.moduleData[i]!.imports do
        db.saveImport modStr imported.module
      let mut pos : Int64 := 0
      for decl in info.decls[i]! do
        -- With inline or table hovers, the type column holds the whole signature (see `loadLinkSignatures`).
        let type := decl.signature?.map RenderedCode.ofString |>.getD RenderedCode.empty
        db.saveNameOnly modStr pos "external" decl.name type decl.declarationRange
        if let some doc := decl.doc? then
          db.saveMarkdownDocstring modStr pos doc
        pos := pos + 1
      for tactic in info.tactics[i]! do
        db.saveTactic modStr tactic

end DocGen4
