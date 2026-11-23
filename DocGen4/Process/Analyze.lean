/-
Copyright (c) 2022 Henrik Böving. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Henrik Böving
-/

import Lean.Elab.Tactic.Doc
import Lean.Meta.Basic
import Lean.Parser.Extension
import Std.Data.HashMap
import Std.Data.HashSet

import DocGen4.Process.Base
import DocGen4.Process.Hierarchy
import DocGen4.Process.DocInfo

namespace DocGen4.Process

open Lean Meta
open Lean.Elab.Tactic.Doc

/-- Represents a non-verso docstring; these will be rendered using `Output.docStringToHtml`. -/
abbrev MarkdownDocstring := String

/--
Member of a module, either a declaration or some module doc string.
-/
inductive ModuleMember where
| docInfo (info : DocInfo) : ModuleMember
| modDoc (doc : ModuleDoc) : ModuleMember
deriving Inhabited

/-- Information about a tactic declaration which will be rendered on the Tactics page.

This datastructure contains slightly different contents compared to a `TacticDoc` to make
it easily serializable as JSON. It is designed to be easy to instantiate,
using `{ tacticDoc with ... }`.
-/
structure TacticInfo (textType : Type) where
  /-- The name of the canonical parser for the tactic -/
  internalName : Name
  /-- The user-facing name to display (typically the first keyword token) -/
  userName : String
  /-- The tags that have been applied to the tactic -/
  tags : Array Name
  /-- The docstring for the tactic, including any extension docstrings. -/
  docString : textType
  /-- Name of the module where the tactic is declared. -/
  definingModule : Name
deriving FromJson, ToJson

/--
A Lean module.
-/
structure Module where
  /--
  Name of the module.
  -/
  name : Name
  /--
  All members of the module, sorted according to their line numbers.
  -/
  members : Array ModuleMember
  imports : Array Name
  /--
  Tactics declared in this module.
  -/
  tactics : Array (TacticInfo MarkdownDocstring)
  deriving Inhabited

/-- A Lean `export` alias and the declaration it should resolve to. -/
structure ExportAlias where
  /-- The module in which the `export` command introduced the alias. -/
  moduleName : Name
  aliasName : Name
  targetName : Name
  deriving Inhabited

/--
The result of running a full doc-gen analysis on a project.
-/
structure AnalyzerResult where
  /--
  The map from module names to indices of the `moduleNames` array.
  -/
  name2ModIdx : Std.HashMap Name ModuleIdx
  /--
  The list of all modules, accessible nicely via `name2ModIdx`.
  -/
  moduleNames : Array Name
  /--
  A map from module names to information about these modules.
  -/
  moduleInfo : Std.HashMap Name Module
  /-- Lean `export` aliases, used to make exported names discoverable in search. -/
  exportAliases : Array ExportAlias := #[]
  /--
  For each rendered declaration, the set of names whose declaration ranges are contained within it.
  Used to determine whether auto-generated projections should receive anchor IDs in the HTML output.

  This field is only populated when the result is read from the database. Prior to that, it is
  empty.
  -/
  containedNames : Std.HashMap Name (Std.HashSet Name) := {}
  deriving Inhabited

namespace ModuleMember

def getDeclarationRange : ModuleMember → DeclarationRange
| docInfo i => i.getDeclarationRange
| modDoc i => i.declarationRange

/--
An order for module members, based on their declaration range.
-/
def order (l r : ModuleMember) : Bool :=
  Position.lt l.getDeclarationRange.pos r.getDeclarationRange.pos

def getName : ModuleMember → Name
| docInfo i => i.getName
| modDoc _ => Name.anonymous

def getDocString : ModuleMember → Option (String ⊕ (VersoDocString × String))
| docInfo i => i.getDocString
| modDoc _ => some (.inl i.doc)

def shouldRender : ModuleMember → Bool
| docInfo i => i.shouldRender
| modDoc _ => true

end ModuleMember

inductive AnalyzeTask where
| analyzePrefixModules (topLevel : Name) : AnalyzeTask
| analyzeConcreteModules (modules : Array Name) : AnalyzeTask

def AnalyzeTask.getLoad (task : AnalyzeTask) : Array Name :=
  match task with
  | .analyzePrefixModules topLevel => #[topLevel]
  | .analyzeConcreteModules modules => modules

/-- Collect tactic info for pages to display in addition to the module docs. -/
def collectTactics (module : Name) (env : Environment) :
    MetaM (Array (TacticInfo MarkdownDocstring)) := do
  let docs ← Elab.Tactic.Doc.allTacticDocs
  let mut contents := #[]
  for doc in docs do
    let some modIdx := env.getModuleIdxFor? doc.internalName | continue
    let definingModule := env.header.moduleNames[modIdx]!
    if module != definingModule then continue
    contents := contents.push {
      doc with
      docString := doc.docString.getD "This tactic has no documentation." ++
        ("\n\n".intercalate doc.extensionDocs.toList)
      tags := doc.tags.toArray,
      definingModule := definingModule,
    }
  return contents

/--
Converts a snippet of a Verso module docstring to a Markdown module docstring. If the snippet can't
be rendered, prints a warning and returns `none`.
-/
def versoSnippetToModuleMember (env : Environment) (module : Name) (snippet : VersoModuleDocs.Snippet) :
    IO (Option ModuleMember) := do
  try
    let doc ← Doc.runMarkdown env <| Doc.MarkdownM.run' <| Doc.ToMarkdown.toMarkdown snippet
    return some <| .modDoc { doc, declarationRange := snippet.declarationRange }
  catch e =>
    let pos := snippet.declarationRange.pos
    IO.println s!"WARNING: Failed to render module docstring in {module} at {pos.line}:{pos.column}: {e}"
    return none

def getAllModuleDocs (relevantModules : Array Name) : MetaM (Std.HashMap Name Module) := do
  let env ← getEnv
  let mut res := Std.HashMap.emptyWithCapacity relevantModules.size
  for module in relevantModules do
    let markdownModDocs := getModuleDoc? env module |>.getD #[] |>.map .modDoc
    let versoModDocs ← getVersoModuleDoc? env module |>.getD #[] |>.filterMapM (versoSnippetToModuleMember env module ·)
    -- This concatenation is OK for two reasons:
    -- * Verso and Markdown module docs can't occur in the same module
    -- * `process` later sorts module docs by their source position
    let modDocs := markdownModDocs ++ versoModDocs
    let some modIdx := env.getModuleIdx? module | unreachable!
    let moduleData := env.header.moduleData[modIdx]!
    let imports := moduleData.imports.map Import.module
    let tactics ← collectTactics module env
    res := res.insert module <| Module.mk module modDocs imports tactics
  return res

def mkOptions : IO DocGenOptions := do
  match ← IO.getEnv "DISABLE_EQUATIONS" with
  | some "1" => return ⟨false⟩
  | _ => return {}

/-- Maps each imported constant to the index of the first module declaring it. -/
private def mkName2ModIdx (env : Environment) : Std.HashMap Name ModuleIdx := Id.run do
  let mut m := {}
  for h : idx in [:env.header.moduleData.size] do
    for n in env.header.moduleData[idx].constNames do
      m := m.insertIfNew n idx
  return m

/-- Collect Lean `export` aliases together with their defining modules. -/
def getExportAliases (env : Environment) : Array ExportAlias := Id.run do
  let mut aliases := #[]
  for _h : i in 0...env.header.moduleNames.size do
    let moduleName := env.header.moduleNames[i]!
    for (aliasName, targetName) in aliasExtension.getModuleEntries env i do
      aliases := aliases.push { moduleName, aliasName, targetName }
  return aliases

/--
Run the doc-gen analysis on all modules that are loaded into the `Environment`
of this `MetaM` run and mentioned by the `AnalyzeTask`.
-/
def process (task : AnalyzeTask) : MetaM AnalyzerResult := do
  let env ← getEnv
  let allModules := env.header.moduleNames
  let relevantModules :=
    match task with
    | .analyzePrefixModules topLevel =>
      let modules := allModules.filter (topLevel.isPrefixOf ·)
      Std.HashSet.insertMany (Std.HashSet.emptyWithCapacity modules.size) modules
    | .analyzeConcreteModules modules =>
      Std.HashSet.insertMany (Std.HashSet.emptyWithCapacity modules.size) modules

  let mut res ← getAllModuleDocs relevantModules.toArray

  let options ← liftM mkOptions

  for (name, cinfo) in env.constants do
    let some modidx := env.getModuleIdxFor? name | unreachable!
    let moduleName := allModules[modidx]!
    if !relevantModules.contains moduleName then
      continue

    res ← tryCatchRuntimeEx
      (do
        let config := {
          maxHeartbeats := 5000000,
          options := ← getOptions,
          fileName := ← getFileName,
          fileMap := ← getFileMap,
        }
        let analysis ← Prod.fst <$> ((DocInfo.ofConstant (name, cinfo)).run options).toIO config { env := env } {} {}
        if let some dinfo := analysis then
          let moduleName := allModules[modidx]!
          let module := res[moduleName]!
          return res.insert moduleName {module with members := module.members.push (ModuleMember.docInfo dinfo)}
        else
          return res
      )
      (fun e => do
        if let some pos := e.getRef.getPos? then
          let pos := (← getFileMap).toPosition pos
          IO.println s!"WARNING: Failed to obtain information in file: {pos}, for: {name}, {← e.toMessageData.toString}"
        else
          IO.println s!"WARNING: Failed to obtain information for: {name}: {← e.toMessageData.toString}"
        return res
      )

  -- TODO: This could probably be faster if we did sorted insert above instead
  for (moduleName, module) in res.toArray do
    res := res.insert moduleName {module with members := module.members.qsort ModuleMember.order}

  return {
    name2ModIdx := mkName2ModIdx env,
    moduleNames := allModules,
    moduleInfo := res,
    exportAliases := getExportAliases env,
  }

open Std (Iterator Iter)

def filterDocInfo [Iterator α Id ModuleMember] (ms : @Iter α ModuleMember) :=
  ms.filterMap fun
    | ModuleMember.docInfo i => some i
    | _ => none

end DocGen4.Process
