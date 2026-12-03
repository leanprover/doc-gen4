/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DocGen4.Output.DocString

/-!
# Native Rendering of Verso Docstrings

Renders lowered Verso docstrings (`DocGen4.LoweredDocString`, see `DocGen4.Process.LowerVerso`)
directly to HTML, instead of going through Lean core's Markdown export and MD4Lean.

For constructs that mean the same thing in both formats (paragraphs, emphasis, lists, maths, plain
code, links and headings), the output matches what the Markdown path produces for core's Markdown
export of the same docstring. The shared pieces (`autoLinkInline`, `linkToHtml`, `headingToHtml`,
`headingIdOfString`) live in `DocGen4.Output.DocString`.

Elaborated references are rendered with exact links. They never fall back to the suffix-guessing
`autoLinkInline`: if a reference has no link target, its code is rendered without links.

Native rendering is opt-in with `DOCGEN_VERSO_RENDER=native`; by default, Verso docstrings are
rendered from their stored Markdown.
-/

namespace DocGen4
namespace Output

open Lean

/-- A footnote collected while rendering a docstring. -/
structure Footnote where
  id : String
  content : Array Html

/-- State for rendering a single Verso docstring. -/
structure VersoRenderState where
  footnotes : Array Footnote := #[]

abbrev VersoM := StateT VersoRenderState HtmlM

namespace Verso

/-- An HTML element with no attributes. -/
private def elem (tag : String) (children : Array Html) : Html := Html.element tag #[] children

/-- Adds a `title` attribute, unless it is empty. -/
private def withTitle (title : String) (attrs : Array (String × String)) : Array (String × String) :=
  if title.isEmpty then attrs else attrs.push ("title", title)

/-- Renders highlighted Lean code. Constants are linked unless `inLink` is set. -/
def hlCodeToHtml (inLink : Bool) (code : HlCode) : VersoM (Array Html) := do
  let mut out := #[]
  for (s, hl?) in code do
    match hl? with
    | none | some .keyword | some (.literal _ none) => out := out.push (Html.text s)
    | some (.const name sig) | some (.field name sig) =>
      match (← if inLink then pure none else constNameToLink? name) with
      | some link => out := out.push (Html.element "a" (withTitle sig #[("href", link)]) #[Html.text s])
      | none => out := out.push (Html.element "span" (withTitle sig #[]) #[Html.text s])
    | some (.var _ type) =>
      out := out.push (Html.element "span" (withTitle type #[("class", "var")]) #[Html.text s])
    | some (.option _ declName) =>
      out := out.push (Html.element "span" #[("title", declName.toString)] #[Html.text s])
    | some (.literal _ (some type)) =>
      out := out.push (Html.element "span" #[("title", type)] #[Html.text s])
  return out

mutual

/--
Renders inline content. `inLink` suppresses auto-linking and reference links inside `<a>`, to avoid
nested anchors.
-/
partial def inlineToHtml (funName : String) (inLink : Bool) :
    Doc.Inline DocInline → VersoM (Array Html)
  | .text s => return #[Html.text s]
  | .linebreak _ => return #[Html.raw "\n"]
  | .emph xs => return #[elem "em" (← inlinesToHtml funName inLink xs)]
  | .bold xs => return #[elem "strong" (← inlinesToHtml funName inLink xs)]
  | .code s => do
    let inner ← if inLink then pure #[Html.text s] else autoLinkInline #[s]
    return #[elem "code" inner]
  -- Maths is rendered with dollar signs, for MathJax.
  | .math .inline m => return #[Html.text s!"${m}$"]
  | .math .display m => return #[Html.text s!"$${m}$$"]
  | .link xs url => do
    let children ← inlinesToHtml funName true xs
    let childText? := if let #[.text s] := xs then some s else none
    return #[← linkToHtml url "" funName childText? children]
  | .footnote name xs => do
    let content ← inlinesToHtml funName inLink xs
    let n := (← get).footnotes.size + 1
    let id := s!"{funName}-fn-{name}"
    modify fun st => { st with footnotes := st.footnotes.push { id, content } }
    let marker := Html.text s!"[{n}]"
    if inLink then
      return #[Html.element "sup" #[("class", "footnote-ref")] #[marker]]
    else
      return #[Html.element "sup" #[("class", "footnote-ref")]
        #[Html.element "a" #[("href", s!"#{id}"), ("id", s!"{id}-ref")] #[marker]]]
  | .image alt url => return #[Html.element "img" #[("src", url), ("alt", alt)] Html.empty]
  | .concat xs => inlinesToHtml funName inLink xs
  | .other elem content => elemToHtml funName inLink elem content

/-- Renders an array of inline content. -/
partial def inlinesToHtml (funName : String) (inLink : Bool) (xs : Array (Doc.Inline DocInline)) :
    VersoM (Array Html) :=
  xs.foldlM (init := #[]) fun acc x => return acc ++ (← inlineToHtml funName inLink x)

/--
Renders a reference to `href` (if any) around the fallback content. Code content is rendered as
`<code><a>…</a></code>`, matching how auto-linked code spans look. Without a target, the content is
rendered without auto-linking.
-/
partial def refToHtml (funName : String) (inLink : Bool) (href? : Option String)
    (attrs : Array (String × String)) (content : Array (Doc.Inline DocInline)) :
    VersoM (Array Html) := do
  match href?, content with
  | some href, #[.code s] =>
    if inLink then return #[elem "code" #[Html.text s]]
    return #[elem "code" #[Html.element "a" (#[("href", href)] ++ attrs) #[Html.text s]]]
  | some href, _ =>
    let inner ← inlinesToHtml funName true content
    if inLink then return inner
    return #[Html.element "a" (#[("href", href)] ++ attrs) inner]
  | none, #[.code s] => return #[Html.element "code" attrs #[Html.text s]]
  | none, _ =>
    let inner ← inlinesToHtml funName true content
    if attrs.isEmpty then return inner
    return #[Html.element "span" attrs inner]

/-- Renders a lowered custom inline element. -/
partial def elemToHtml (funName : String) (inLink : Bool) (e : DocInline)
    (content : Array (Doc.Inline DocInline)) : VersoM (Array Html) := do
  match e with
  | .declRef name sig =>
    refToHtml funName inLink (← constNameToLink? name) (withTitle sig #[]) content
  | .moduleRef name =>
    let href? ← if (← getResult).moduleNames.contains name then
        some <$> (moduleNameToLink name : BaseHtmlM String)
      else pure none
    refToHtml funName inLink href? #[] content
  | .tacticRef internalName =>
    let href := s!"{← (getRoot : BaseHtmlM String)}tactics.html#{internalName}"
    refToHtml funName inLink (some href) #[] content
  | .optionRef _ declName =>
    refToHtml funName inLink none #[("title", declName.toString)] content
  | .highlighted code => return #[elem "code" (← hlCodeToHtml inLink code)]
  | .classed cssClass =>
    return #[Html.element "span" #[("class", cssClass)] (← inlinesToHtml funName true content)]
  | .unknown _ => inlinesToHtml funName inLink content

end

/--
Removes trailing whitespace from inline content. MD4Lean strips it from the end of a paragraph, and
Verso keeps the source's final newline, so this keeps paragraphs identical to the Markdown path.
-/
partial def trimInlinesEnd (xs : Array (Doc.Inline DocInline)) : Array (Doc.Inline DocInline) :=
  match xs.back? with
  | some (.text s) =>
    let s' := s.trimAsciiEnd.copy
    if s'.isEmpty then trimInlinesEnd xs.pop else xs.pop.push (.text s')
  | some (.linebreak _) => trimInlinesEnd xs.pop
  | some (.concat ys) => xs.pop.push (.concat (trimInlinesEnd ys))
  | _ => xs

/-- Removes leading whitespace from inline content, like `trimInlinesEnd`. -/
partial def trimInlinesStart (xs : Array (Doc.Inline DocInline)) : Array (Doc.Inline DocInline) :=
  match (xs[0]? : Option (Doc.Inline DocInline)) with
  | some (.text s) =>
    let s' := s.trimAsciiStart.copy
    if s'.isEmpty then trimInlinesStart (xs.extract 1) else #[.text s'] ++ xs.extract 1
  | some (.linebreak _) => trimInlinesStart (xs.extract 1)
  | some (.concat ys) => #[.concat (trimInlinesStart ys)] ++ xs.extract 1
  | _ => xs

mutual

/-- Renders block content. -/
partial def blockToHtml (funName : String) : Doc.Block DocInline DocBlock → VersoM (Array Html)
  | .para xs =>
    return #[elem "p" (← inlinesToHtml funName false (trimInlinesStart (trimInlinesEnd xs)))]
  | .code s => return #[elem "pre" #[elem "code" (← autoLinkInline #[s])]]
  | .ul items => do
    let lis ← items.mapM fun item => return elem "li" (← blocksToHtml funName item.contents)
    return #[elem "ul" lis]
  | .ol start items => do
    let lis ← items.mapM fun item => return elem "li" (← blocksToHtml funName item.contents)
    -- Core's Markdown export starts numbering at `max 1 start`.
    let start := max 1 start.toNat
    let attrs := if start != 1 then #[("start", toString start)] else #[]
    return #[Html.element "ol" attrs lis]
  | .dl items => do
    let mut out := #[]
    for item in items do
      out := out.push (elem "dt" (← inlinesToHtml funName false item.term))
      out := out.push (elem "dd" (← blocksToHtml funName item.desc))
    return #[elem "dl" out]
  | .blockquote bs => return #[elem "blockquote" (← blocksToHtml funName bs)]
  | .concat bs => blocksToHtml funName bs
  | .other (.highlighted code) _ =>
    return #[elem "pre" #[elem "code" (← hlCodeToHtml false code)]]
  | .other (.codeLang lang) content => do
    let text := String.join (content.toList.map fun | .code s => s | _ => "")
    return #[elem "pre" #[Html.element "code" #[("class", s!"language-{lang}")] #[Html.text text]]]
  | .other (.classed cssClass) content => do
    return #[Html.element "div" #[("class", cssClass)] (← blocksToHtml funName content)]
  | .other (.unknown _) content => blocksToHtml funName content

/-- Renders an array of blocks. -/
partial def blocksToHtml (funName : String) (bs : Array (Doc.Block DocInline DocBlock)) :
    VersoM (Array Html) :=
  bs.foldlM (init := #[]) fun acc b => return acc ++ (← blockToHtml funName b)

end

/--
Renders a part (a section with a heading). Level 0 is `<h1>`, matching core's Markdown export, which
renders a part at level `n` with `n + 1` hashes.
-/
partial def partToHtml (funName : String) (level : Nat) (p : Doc.Part DocInline DocBlock Empty) :
    VersoM (Array Html) := do
  let title ← inlinesToHtml funName false p.title
  let id := headingIdOfString (String.join (p.title.toList.map inlinePlaintext))
  let heading := headingToHtml (min (level + 1) 6) id title
  let content ← blocksToHtml funName p.content
  let subParts ← p.subParts.foldlM (init := #[]) fun acc sp =>
    return acc ++ (← partToHtml funName (level + 1) sp)
  return #[heading] ++ content ++ subParts

/-- Renders the collected footnotes as a list. -/
def footnotesToHtml (fns : Array Footnote) : Array Html :=
  if fns.isEmpty then #[] else
  #[Html.element "ol" #[("class", "footnotes")] <| fns.map fun fn =>
    Html.element "li" #[("id", fn.id)]
      (fn.content ++ #[Html.text " ", Html.element "a" #[("href", s!"#{fn.id}-ref")] #[Html.text "↩"]])]

end Verso

open Verso in
/-- Renders a lowered Verso docstring natively. -/
def versoDocStringToHtml (d : LoweredDocString) (funName : String) : HtmlM (Array Html) := do
  let act : VersoM (Array Html) := do
    let text ← blocksToHtml funName d.text
    let parts ← d.subsections.foldlM (init := #[]) fun acc p =>
      return acc ++ (← partToHtml funName 0 p)
    return text ++ parts
  let (html, st) ← act.run {}
  return html ++ footnotesToHtml st.footnotes

open Verso in
/--
Renders a lowered Verso module docstring snippet natively. Each section's heading level comes from
its absolute nesting level, so a snippet that continues a section opened by an earlier snippet gets
the same levels as the Markdown path, where level `n` is rendered with `n + 1` hashes.
-/
def versoModuleDocToHtml (d : LoweredModuleDoc) : HtmlM (Array Html) := do
  let act : VersoM (Array Html) := do
    let text ← blocksToHtml "" d.text
    let sections ← d.sections.foldlM (init := #[]) fun acc (level, p) =>
      return acc ++ (← partToHtml "" level p)
    return text ++ sections
  let (html, st) ← act.run {}
  return html ++ footnotesToHtml st.footnotes

/--
Converts a module docstring to HTML. A Verso module docstring is rendered natively in native mode
(`DOCGEN_VERSO_RENDER=native`) when its lowered form is available and doesn't prefer Markdown;
otherwise its Markdown is rendered.
-/
def moduleDocToHtml (markdown : String) (lowered? : Option LoweredModuleDoc) :
    HtmlM (Array Html) := do
  if (← getVersoRenderMode) == .native then
    if let some lowered := lowered? then
      if !lowered.preferMarkdown then
        return ← versoModuleDocToHtml lowered
  markdownDocStringToHtml markdown ""

/--
Converts a docstring to HTML. Verso docstrings are rendered natively in native mode
(`DOCGEN_VERSO_RENDER=native`) when their lowered form is available and doesn't prefer Markdown;
otherwise their stored Markdown is rendered.
-/
def docStringToHtml (docString : DocString) (funName : String) : HtmlM (Array Html) := do
  match docString with
  | .inl md => markdownDocStringToHtml md funName
  | .inr v =>
    if (← getVersoRenderMode) == .native then
      if let some lowered := v.lowered? then
        if !lowered.preferMarkdown then
          return ← versoDocStringToHtml lowered funName
    markdownDocStringToHtml v.markdown funName

end Output
end DocGen4
