/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Lean
import SQLite

/-!
# Lowered Verso Docstrings

Verso docstrings (`VersoDocString`) contain custom elements (`ElabInline`/`ElabBlock`) whose payloads
are opaque `Dynamic` values. Interpreting them requires the `Environment` that defined their types,
which is only available during the analysis phase. The HTML phase reads from the database and has no
`Environment`.

To bridge the two, the analysis phase *lowers* each custom element into one constructor of the
small, closed vocabulary defined here (`DocInline`/`DocBlock`). These types contain no `Dynamic`
values, so they can be serialized with derived `ToBinary`/`FromBinary` instances and rendered
natively in the HTML phase (see `DocGen4.Output.VersoDocString`).

In the lowered tree, each custom element is still represented by `Doc.Inline.other`/
`Doc.Block.other`, and its content array is the element's fallback content (as in Verso), which the
renderer uses whenever it can't do better (for instance, a `declRef` to a declaration that is not
documented).

The lowering itself lives in `DocGen4.Process.LowerVerso`.
-/

namespace DocGen4

open Lean SQLite.Blob

/--
Semantic highlighting for a token of Lean code. This is `Lean.Doc.DocHighlight` with its `Format`
fields pre-rendered to strings, and without the `FVarId`s that are meaningless outside the
elaborator.
-/
inductive Hl where
  /-- A global constant, with its signature. -/
  | const (name : Name) (signature : String)
  /-- A local variable, with its type. -/
  | var (userName : Name) (type : String)
  /-- A structure field. `name` and `signature` refer to the projection function. -/
  | field (name : Name) (signature : String)
  /-- A compiler option. -/
  | option (name declName : Name)
  /-- A keyword, such as `fun` or `def`. -/
  | keyword
  /-- A literal of the given syntax kind, with its type if known. -/
  | literal (kind : Name) (type? : Option String)
deriving Inhabited, BEq, Repr, ToBinary, FromBinary

/-- A sequence of code tokens, each with optional highlighting. -/
abbrev HlCode := Array (String × Option Hl)

/--
The inline custom elements that the HTML phase knows how to draw. Each one appears as the
container of a `Doc.Inline.other` whose content is the fallback content.
-/
inductive DocInline where
  /--
  An exact reference to a declaration, with its signature for the hover title. The fallback content
  is the source spelling, which may differ from `name` (e.g. `{name (full := Foo.bar)}`bar``).
  -/
  | declRef (name : Name) (signature : String)
  /-- A reference to a module. -/
  | moduleRef (name : Name)
  /-- A reference to a tactic, identified by its internal (syntax kind) name. -/
  | tacticRef (internalName : Name)
  /-- A reference to a compiler option. -/
  | optionRef (name declName : Name)
  /-- Highlighted Lean code. -/
  | highlighted (code : HlCode)
  /-- Generic styling: the fallback content is wrapped in a `<span>` with this CSS class. -/
  | classed (cssClass : String)
  /-- An element that could not be lowered. Only its fallback content is rendered. -/
  | unknown (typeName : Name)
deriving Inhabited, BEq, Repr, ToBinary, FromBinary

/--
The block custom elements that the HTML phase knows how to draw. Each one appears as the container of
a `Doc.Block.other` whose content is the fallback content.
-/
inductive DocBlock where
  /-- A block of highlighted Lean code. -/
  | highlighted (code : HlCode)
  /-- A code block in the given language. The fallback content is a `Doc.Block.code`. -/
  | codeLang (language : String)
  /-- Generic styling: the fallback content is wrapped in a `<div>` with this CSS class. -/
  | classed (cssClass : String)
  /-- An element that could not be lowered. Only its fallback content is rendered. -/
  | unknown (typeName : Name)
deriving Inhabited, BEq, Repr, ToBinary, FromBinary

/-- A Verso docstring whose custom elements have been lowered to `DocInline`/`DocBlock`. -/
structure LoweredDocString where
  text : Array (Doc.Block DocInline DocBlock)
  subsections : Array (Doc.Part DocInline DocBlock Empty)
  /-- The types of the custom elements that had no lowering, for diagnostics. -/
  unknownTypes : Array Name := #[]
  /--
  Whether the docstring should be rendered from its stored Markdown even in native mode. This is set
  when it contains an element type that has no native lowering but does have a core Markdown
  renderer (`@[doc_inline_md]`/`@[doc_block_md]`), whose output would otherwise be lost.
  -/
  preferMarkdown : Bool := false
deriving Inhabited

/--
A snippet of a Verso module docstring (one `/-! ... -/` comment, see `Lean.VersoModuleDocs.Snippet`)
whose custom elements have been lowered to `DocInline`/`DocBlock`.

Unlike a declaration docstring, a snippet's sections are not nested: each one carries its absolute
nesting level, because a snippet may continue a section opened by an earlier snippet of the same
module. Level 0 is a top-level `#` header.
-/
structure LoweredModuleDoc where
  /-- The text before the snippet's first header. -/
  text : Array (Doc.Block DocInline DocBlock)
  /-- The snippet's sections, with their nesting levels. Their `subParts` are empty. -/
  sections : Array (Nat × Doc.Part DocInline DocBlock Empty)
  /-- The types of the custom elements that had no lowering, for diagnostics. -/
  unknownTypes : Array Name := #[]
  /-- As for `LoweredDocString.preferMarkdown`. -/
  preferMarkdown : Bool := false
deriving Inhabited

/--
A Verso docstring, as carried from the analysis phase to the HTML phase.
-/
structure VersoDocInfo where
  /--
  The raw docstring. It is stored in the database for other consumers, but isn't read back, so it is
  only present during the analysis phase.
  -/
  raw? : Option VersoDocString := none
  /--
  The docstring with its custom elements lowered, for native rendering. When reading from the
  database it is only decoded in native rendering mode (see `versoRenderMode`), so it is `none` in
  Markdown mode or if it couldn't be decoded.
  -/
  lowered? : Option LoweredDocString
  /--
  The docstring rendered to Markdown by Lean core, used for search, for the
  `DOCGEN_VERSO_RENDER=markdown` fallback, and for A/B comparison.
  -/
  markdown : String
deriving Inhabited

/-- How Verso docstrings are rendered to HTML. -/
inductive VersoRenderMode where
  /-- Render the Markdown produced by Lean core (the default). -/
  | markdown
  /-- Render the lowered Verso tree natively. -/
  | native
deriving Inhabited, BEq, Repr

/--
Reads the Verso rendering mode from the `DOCGEN_VERSO_RENDER` environment variable. Native rendering
is opt-in with `DOCGEN_VERSO_RENDER=native`; anything else selects Markdown.
-/
def versoRenderMode : IO VersoRenderMode := do
  if (← IO.getEnv "DOCGEN_VERSO_RENDER") == some "native" then return .native
  else return .markdown

/--
Extracts the plain text of inline content. Footnotes are omitted. This is used for heading ids, so
it should agree with the plain text that MD4Lean finds in the Markdown export of the same content.
-/
partial def inlinePlaintext : Doc.Inline i → String
  | .text s | .code s | .linebreak s | .math _ s => s
  | .emph xs | .bold xs | .concat xs | .link xs _ | .other _ xs =>
    String.join (xs.map inlinePlaintext).toList
  | .footnote _ _ => ""
  | .image alt _ => alt

/-- A docstring: either Markdown or Verso. -/
abbrev DocString := String ⊕ VersoDocInfo

/-- The Markdown form of a docstring. -/
def DocString.markdown : DocString → String
  | .inl md => md
  | .inr v => v.markdown

end DocGen4
