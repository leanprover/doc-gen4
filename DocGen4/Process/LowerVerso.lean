/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Lean
import DocGen4.LoweredDocString

/-!
# Lowering Verso Docstrings

Turns the custom elements of a `VersoDocString` into doc-gen4's closed vocabulary
(`DocGen4.DocInline`/`DocGen4.DocBlock`). This runs during the analysis phase, where the
`Environment` is available, so that the HTML phase never sees an opaque `Dynamic` value.

Lowering is driven by handlers keyed by the element's type name (`InlineLowering`/`BlockLowering`).
Like verso-literate's `@[inline_to_literate]` handlers, a handler is monadic, receives the element's
payload and its *already-lowered* fallback content, and returns lowered nodes (possibly several), or
`none` to decline. Each handler runs with a heartbeat budget; if it fails, the fallback content is
used instead, mirroring core's `Lean.Doc.withRendererFallback`.

Elements whose type has no handler keep their fallback content and are recorded in
`LoweredDocString.unknownTypes`. If such a type has a core Markdown renderer, the docstring is marked
`preferMarkdown`, so that the HTML phase uses the stored Markdown instead of losing that renderer's
output.

A reference that couldn't be checked when the docstring was elaborated, such as a forward reference
`{name (scope := "Some.Module")}`Foo.bar``, is stored as a deferred check (`Lean.Doc.DeferredCheck`)
and appears in the docstring as `ElabInline.deferred index`. By the time doc-gen4 runs, the whole
environment is available, so a deferred name check whose name now resolves is lowered exactly like
a `{name}` reference. Other deferred elements keep their fallback content.
-/

namespace DocGen4.Process

open Lean Meta Elab Doc

/--
Lowers a custom inline element. Receives the payload and the lowered fallback content. Returns
`none` if the payload isn't of the expected type.
-/
abbrev InlineLowering :=
  Dynamic → Array (Doc.Inline DocInline) → MetaM (Option (Array (Doc.Inline DocInline)))

/--
Lowers a custom block element. Receives the payload and the lowered fallback content. Returns `none`
if the payload isn't of the expected type.
-/
abbrev BlockLowering :=
  Dynamic → Array (Doc.Block DocInline DocBlock) → MetaM (Option (Array (Doc.Block DocInline DocBlock)))

/-- The heartbeat budget for lowering a single element, in raw heartbeats. -/
def lowerElementHeartbeats : Nat := 200000 * 1000

/--
Runs `act` with a fresh heartbeat budget. If it fails or runs out of heartbeats, the state is
restored and `fallback` is returned.
-/
def withLoweringFallback (fallback : α) (act : MetaM α) : MetaM α := do
  let saved ← saveState
  let now ← IO.getNumHeartbeats
  let budgeted := withTheReader Core.Context
    ({ · with maxHeartbeats := lowerElementHeartbeats, initHeartbeats := now }) act
  tryCatchRuntimeEx budgeted fun _ => do
    saved.restore
    pure fallback

/-- Lowers a `DocHighlight`, rendering its `Format`s to strings. -/
def lowerHighlight : DocHighlight → Hl
  | .const name sig => .const name sig.pretty
  | .var userName _ type => .var userName type.pretty
  | .field name sig => .field name sig.pretty
  | .option name declName => .option name declName
  | .keyword => .keyword
  | .literal kind type? => .literal kind (type?.map (·.pretty))

/-- Lowers highlighted code. -/
def lowerDocCode (code : DocCode) : HlCode :=
  code.code.map fun (s, hl?) => (s, hl?.map lowerHighlight)

/--
The signature of a constant, for hover titles. Returns the empty string if it can't be
pretty-printed, so that a failure here never loses the reference itself.
-/
def signatureString (name : Name) : MetaM String := do
  if !(← getEnv).contains name then return ""
  withLoweringFallback "" do
    return toString (← PrettyPrinter.ppSignature name).fmt

namespace Builtin

/-- Wraps the fallback content in a single inline element. -/
private def wrapI (x : DocInline) (content : Array (Doc.Inline DocInline)) :
    MetaM (Option (Array (Doc.Inline DocInline))) :=
  pure (some #[.other x content])

/-- Wraps the fallback content in a single block element. -/
private def wrapB (x : DocBlock) (content : Array (Doc.Block DocInline DocBlock)) :
    MetaM (Option (Array (Doc.Block DocInline DocBlock))) :=
  pure (some #[.other x content])

def const : InlineLowering := fun val content => do
  let some d := val.get? Data.Const | return none
  wrapI (.declRef d.name (← signatureString d.name)) content

def «local» : InlineLowering := fun val content => do
  let some d := val.get? Data.Local | return none
  let type ← withLCtx d.lctx {} do return toString (← ppExpr d.type)
  let text := String.join (content.map inlinePlaintext).toList
  let text := if text.isEmpty then d.name.toString else text
  wrapI (.highlighted #[(text, some (.var d.name type))]) content

def tactic : InlineLowering := fun val content => do
  let some d := val.get? Data.Tactic | return none
  wrapI (.tacticRef d.name) content

/-- Conv tactics aren't listed on the tactics page, so there's nothing to link to. -/
def convTactic : InlineLowering := fun val content => do
  let some _ := val.get? Data.ConvTactic | return none
  wrapI (.classed "conv_tactic") content

def moduleName : InlineLowering := fun val content => do
  let some d := val.get? Data.ModuleName | return none
  wrapI (.moduleRef d.module) content

def option : InlineLowering := fun val content => do
  let some d := val.get? Data.Option | return none
  wrapI (.optionRef d.name d.declName) content

def leanTerm : InlineLowering := fun val content => do
  let some d := val.get? Data.LeanTerm | return none
  wrapI (.highlighted (lowerDocCode d.term)) content

def leanBlockInline : InlineLowering := fun val content => do
  let some d := val.get? Data.LeanBlock | return none
  wrapI (.highlighted (lowerDocCode d.commands)) content

def setOption : InlineLowering := fun val content => do
  let some d := val.get? Data.SetOption | return none
  wrapI (.highlighted (lowerDocCode d.term)) content

def atom : InlineLowering := fun val content => do
  let some _ := val.get? Data.Atom | return none
  let text := String.join (content.map inlinePlaintext).toList
  wrapI (.highlighted #[(text, some .keyword)]) content

/-- An element that is drawn as its fallback content wrapped in a span with the given class. -/
def classed (cssClass : String) (typeName : Name) : InlineLowering := fun val content => do
  if val.typeName != typeName then return none
  wrapI (.classed cssClass) content

def leanBlock : BlockLowering := fun val content => do
  let some d := val.get? Data.LeanBlock | return none
  wrapB (.highlighted (lowerDocCode d.commands)) content

def leanTermBlock : BlockLowering := fun val content => do
  let some d := val.get? Data.LeanTerm | return none
  wrapB (.highlighted (lowerDocCode d.term)) content

def setOptionBlock : BlockLowering := fun val content => do
  let some d := val.get? Data.SetOption | return none
  wrapB (.highlighted (lowerDocCode d.term)) content

end Builtin

/-- The built-in inline lowerings, keyed by the element's type name. -/
def builtinInlineLowerings : NameMap InlineLowering :=
  [ (``Data.Const, Builtin.const),
    (``Data.Local, Builtin.local),
    (``Data.Tactic, Builtin.tactic),
    (``Data.ConvTactic, Builtin.convTactic),
    (``Data.ModuleName, Builtin.moduleName),
    (``Data.Option, Builtin.option),
    (``Data.LeanTerm, Builtin.leanTerm),
    (``Data.LeanBlock, Builtin.leanBlockInline),
    (``Data.SetOption, Builtin.setOption),
    (``Data.Atom, Builtin.atom),
    (``Data.Attributes, Builtin.classed "attr" ``Data.Attributes),
    (``Data.Attribute, Builtin.classed "attr" ``Data.Attribute),
    (``Data.SyntaxCat, Builtin.classed "syntax_cat" ``Data.SyntaxCat),
    (``Data.Syntax, Builtin.classed "syntax" ``Data.Syntax)
  ].foldl (init := {}) fun m (n, h) => m.insert n h

/-- The built-in block lowerings, keyed by the element's type name. -/
def builtinBlockLowerings : NameMap BlockLowering :=
  [ (``Data.LeanBlock, Builtin.leanBlock),
    (``Data.LeanTerm, Builtin.leanTermBlock),
    (``Data.SetOption, Builtin.setOptionBlock)
  ].foldl (init := {}) fun m (n, h) => m.insert n h

/-- The lowering handlers in use. -/
structure Lowerings where
  inline : NameMap InlineLowering := builtinInlineLowerings
  block : NameMap BlockLowering := builtinBlockLowerings
  /--
  The deferred checks recorded for the docstring being lowered, which `ElabInline.deferred index`
  refers to by their `index`.
  -/
  deferred : Array DeferredCheck := #[]

/-- Accumulated information about a docstring being lowered. -/
structure LowerState where
  unknownTypes : NameSet := {}
  preferMarkdown : Bool := false

abbrev LowerM := ReaderT Lowerings <| StateRefT LowerState MetaM

/-- Records that an element of type `typeName` had no lowering. -/
def recordUnknown (typeName : Name) (isBlock : Bool) : LowerM Unit := do
  let hasMd ←
    try
      if isBlock then pure (← blockRendererFor typeName).isSome
      else pure (← inlineRendererFor typeName).isSome
    catch _ => pure false
  modify fun s => {
    unknownTypes := s.unknownTypes.insert typeName
    preferMarkdown := s.preferMarkdown || hasMd
  }

/--
Resolves the name of a deferred `{name}` check in the scope (namespace, open declarations and
options) of the reference site, as the deferred-check linter does. Returns `none` if the check is not
a name check or the name doesn't resolve to exactly one constant.
-/
def resolveDeferredName (c : DeferredCheck) : MetaM (Option Name) := do
  let some ⟨name⟩ := c.check.get? PostponedName | return none
  withLoweringFallback none do
    withTheReader Core.Context
        (fun ctx => { ctx.setOptions c.options with
          currNamespace := c.currNamespace, openDecls := c.openDecls }) do
      -- `resolveGlobalConstNoOverload` doesn't realize reserved names, so lowering never modifies
      -- the environment.
      return some (← resolveGlobalConstNoOverload (mkIdent name))

/--
The deferred checks recorded for the docstring at `site` in the imported module `module`, which
`ElabInline.deferred` elements of that docstring refer to.
-/
def deferredChecksFor (env : Environment) (module : Name) (site : DeferredCheckSite) :
    Array DeferredCheck := Id.run do
  let some idx := env.getModuleIdx? module | return #[]
  return deferredCheckExt.getModuleEntries env idx |>.filter (·.site == site)

/-- Lowers the deferred element with the given index, if its check now succeeds. -/
def lowerDeferredInline (index : Nat) (content : Array (Doc.Inline DocInline)) :
    LowerM (Option (Doc.Inline DocInline)) := do
  let some c := (← read).deferred.find? (·.index == index) | return none
  let some name ← resolveDeferredName c | return none
  return some (.other (.declRef name (← signatureString name)) content)

/-- Collapses lowered nodes into one. -/
private def oneInline : Array (Doc.Inline DocInline) → Doc.Inline DocInline
  | #[x] => x
  | xs => .concat xs

private def oneBlock : Array (Doc.Block DocInline DocBlock) → Doc.Block DocInline DocBlock
  | #[x] => x
  | xs => .concat xs

/-- Lowers inline content. -/
partial def lowerInline : Doc.Inline ElabInline → LowerM (Doc.Inline DocInline)
  | .text s => pure (.text s)
  | .linebreak s => pure (.linebreak s)
  | .emph xs => .emph <$> xs.mapM lowerInline
  | .bold xs => .bold <$> xs.mapM lowerInline
  | .code s => pure (.code s)
  | .math mode s => pure (.math mode s)
  | .link xs url => (.link · url) <$> xs.mapM lowerInline
  | .footnote name xs => .footnote name <$> xs.mapM lowerInline
  | .image alt url => pure (.image alt url)
  | .concat xs => .concat <$> xs.mapM lowerInline
  -- Deferred checks that now succeed are lowered like the element they stand for. The others use
  -- their fallback content.
  | .other (.deferred index) xs => do
    let content ← xs.mapM lowerInline
    return (← lowerDeferredInline index content).getD (.concat content)
  | .other (.custom val) xs => do
    let content ← xs.mapM lowerInline
    let fallback := .other (.unknown val.typeName) content
    match (← read).inline.find? val.typeName with
    | some h =>
      let res ← withLoweringFallback none (h val content)
      return res.map oneInline |>.getD (.concat content)
    | none =>
      recordUnknown val.typeName (isBlock := false)
      return fallback

/-- Lowers block content. -/
partial def lowerBlock : Doc.Block ElabInline ElabBlock → LowerM (Doc.Block DocInline DocBlock)
  | .para xs => .para <$> xs.mapM lowerInline
  | .code s => pure (.code s)
  | .ul items => .ul <$> items.mapM fun ⟨bs⟩ => (⟨·⟩) <$> bs.mapM lowerBlock
  | .ol start items => .ol start <$> items.mapM fun ⟨bs⟩ => (⟨·⟩) <$> bs.mapM lowerBlock
  | .dl items => .dl <$> items.mapM fun ⟨term, desc⟩ =>
      Doc.DescItem.mk <$> term.mapM lowerInline <*> desc.mapM lowerBlock
  | .blockquote bs => .blockquote <$> bs.mapM lowerBlock
  | .concat bs => .concat <$> bs.mapM lowerBlock
  | .other (.deferred _) bs => .concat <$> bs.mapM lowerBlock
  | .other (.custom val) bs => do
    let content ← bs.mapM lowerBlock
    match (← read).block.find? val.typeName with
    | some h =>
      let res ← withLoweringFallback none (h val content)
      return res.map oneBlock |>.getD (.concat content)
    | none =>
      recordUnknown val.typeName (isBlock := true)
      return .other (.unknown val.typeName) content

/-- Lowers a document part (a section with a heading). -/
partial def lowerPart (p : Doc.Part ElabInline ElabBlock Empty) :
    LowerM (Doc.Part DocInline DocBlock Empty) := do
  return {
    title := ← p.title.mapM lowerInline
    titleString := p.titleString
    metadata := p.metadata
    content := ← p.content.mapM lowerBlock
    subParts := ← p.subParts.mapM lowerPart
  }

/--
Lowers a Verso docstring. `deferred` are the deferred checks recorded for it, and `extraText` is
text appended to it from other docstrings (such as tactic extensions), whose deferred elements
can't be resolved because their checks belong to those other docstrings.
-/
def lowerVersoDocString (v : VersoDocString) (deferred : Array DeferredCheck := #[])
    (extraText : Array (Doc.Block ElabInline ElabBlock) := #[]) (lowerings : Lowerings := {}) :
    MetaM LoweredDocString := do
  let act : LowerM _ := do
    let text ← withReader ({ · with deferred }) <| v.text.mapM lowerBlock
    let extra ← extraText.mapM lowerBlock
    return (text ++ extra, ← withReader ({ · with deferred }) <| v.subsections.mapM lowerPart)
  let ((text, subsections), st) ← (act.run lowerings).run {}
  return {
    text, subsections
    unknownTypes := st.unknownTypes.toArray
    preferMarkdown := st.preferMarkdown
  }

/--
Lowers a snippet of a Verso module docstring. Its sections keep their absolute nesting levels.
-/
def lowerModuleDocSnippet (snippet : VersoModuleDocs.Snippet) (deferred : Array DeferredCheck := #[])
    (lowerings : Lowerings := {}) : MetaM LoweredModuleDoc := do
  let lowerings := { lowerings with deferred }
  let act : LowerM _ := do
    let text ← snippet.text.mapM lowerBlock
    let sections ← snippet.sections.mapM fun (level, _, part) => return (level, ← lowerPart part)
    return (text, sections)
  let ((text, sections), st) ← (act.run lowerings).run {}
  return {
    text, sections
    unknownTypes := st.unknownTypes.toArray
    preferMarkdown := st.preferMarkdown
  }

end DocGen4.Process
