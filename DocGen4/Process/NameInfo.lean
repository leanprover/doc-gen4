/-
Copyright (c) 2022 Henrik Böving. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Henrik Böving
-/
import Lean

import DocGen4.Process.Base
import DocGen4.Process.Attributes
import DocGen4.RenderedCode
import DocGen4.Process.LowerVerso

namespace DocGen4.Process
open Lean Meta

open Lean.Parser.Tactic.Doc in
/-- Gets the rendered extensions for the given canonical tactic name as Verso content -/
def getTacticExtensionText (env : Environment) (tactic : Name) : Option (Doc.Block ElabInline ElabBlock) :=
  let exts := getTacticExtensions env tactic
  if exts.size == 0 then none
  else
    some <| .concat #[
      .para #[.text "Extensions:"],
      .ul <| exts.map (⟨#[.para #[.text ·]]⟩)
    ]

open Lean.Parser.Term.Doc in
/--
Renders the recommended spellings for the given declaration into Verso content for appending to
the docstring.
-/
def getRecommendedSpellingText (env : Environment) (declName : Name) : Option (Doc.Block ElabInline ElabBlock) := Id.run do
  let spellings := getRecommendedSpellingsForName env declName
  if spellings.size == 0 then none
  else some <| .concat #[
    .para #[.text "Conventions for notations in identifiers:"],
    .ul (spellings.map bullet)
  ]
where
  bullet (spelling : RecommendedSpelling) : Doc.ListItem (Doc.Block ElabInline ElabBlock) :=
    let firstLine : Array (Doc.Inline ElabInline) := #[
      .text "The recommended spelling of ",
      .code spelling.«notation»,
      .text " in identifiers is ",
      .code spelling.recommendedSpelling
    ]
    let additionalInfoLines := spelling.additionalInformation?.map (·.split '\n' |>.toStringList)
    match additionalInfoLines with
    | none | some [] =>
      .mk #[.para (firstLine ++ #[.text ".", .linebreak "\n", .linebreak "\n"])]
    | some [l] =>
      .mk #[.para (firstLine ++ #[.text s!" ({l.trimAsciiEnd}).", .linebreak "\n", .linebreak "\n"])]
    | some ls =>
      .mk <| #[.para (firstLine ++ #[.text "."])] ++ additionalInfoBlocks ls
  additionalInfoBlocks (lines : List String) : Array (Doc.Block ElabInline ElabBlock) := Id.run do
    let mut blocks := #[]
    let mut paragraph := #[]
    for line in lines do
      let line := line.trimAscii.copy
      if line.isEmpty then
        if !paragraph.isEmpty then
          blocks := blocks.push (.para #[.text (String.intercalate " " paragraph.toList)])
          paragraph := #[]
      else
        paragraph := paragraph.push line
    if !paragraph.isEmpty then
      blocks := blocks.push (.para #[.text (String.intercalate " " paragraph.toList)])
    return blocks


open Lean.Parser.Tactic.Doc in
open Lean.Parser.Term.Doc in
/--
Gets the docstring of a declaration. Verso docstrings are returned in their raw form, lowered for
native rendering, and rendered to Markdown by Lean core.
-/
def getDocString? (name : Name) : MetaM (Option DocString) := do
  let env ← getEnv
  let name := alternativeOfTactic env name |>.getD name
  match (← findInternalDocString? env name) with
  | none => return none
  | some (.inr verso) =>
    let exts := getTacticExtensionText env name |>.map (#[·]) |>.getD #[]
    let spellings := getRecommendedSpellingText env name |>.map (#[·]) |>.getD #[]
    let deferred :=
      if let some modIdx := env.getModuleIdxFor? name then
        deferredChecksFor env env.header.moduleNames[modIdx]! (.decl name)
      else #[]
    let lowered ← lowerVersoDocString verso deferred (extraText := exts ++ spellings)
    let verso := { verso with text := verso.text ++ exts ++ spellings }
    let markdown ← versoDocToMarkdown env verso
    return some <| .inr { raw? := some verso, lowered? := some lowered, markdown }
  | some (.inl _) =>
    return (·.map .inl) (← Lean.findDocString? env name)


def NameInfo.ofTypedName (n : Name) (t : Expr) : MetaM NameInfo := do
  return { name := n, type := ← prettyPrintTerm t, doc := ← getDocString? n}

/--
Pretty prints a `Lean.Parser.Term.bracketedBinder`.
-/
private def prettyPrintBinder (stx : Syntax) (infos : SubExpr.PosMap Elab.Info) : MetaM RenderedCode := do
  let fmt ← PrettyPrinter.format Parser.Term.bracketedBinder.formatter stx
  let tt := Widget.TaggedText.prettyTagged fmt
  let ctx := {
    env := ← getEnv
    mctx := ← getMCtx
    options := ← getOptions
    currNamespace := ← getCurrNamespace
    openDecls := ← getOpenDecls
    fileMap := default,
    ngen := ← getNGen
  }
  return renderTagged (← Widget.tagCodeInfos ctx infos tt)

private def prettyPrintTermStx (stx : Term) (infos : SubExpr.PosMap Elab.Info) : MetaM RenderedCode := do
  let fmt ← PrettyPrinter.formatTerm stx
  let tt := Widget.TaggedText.prettyTagged fmt
  let ctx := {
    env := ← getEnv
    mctx := ← getMCtx
    options := ← getOptions
    currNamespace := ← getCurrNamespace
    openDecls := ← getOpenDecls
    fileMap := default,
    ngen := ← getNGen
  }
  return renderTagged (← Widget.tagCodeInfos ctx infos tt)

def Info.ofTypedName (n : Name) (t : Expr) : MetaM Info := do
  -- Use the main signature delaborator. We need to run sanitization, parenthesization, and formatting ourselves
  -- to be able to extract the pieces of the signature right before they are formatted
  -- and then format them individually.
  let (sigStx, infos) ← withTheReader Core.Context ({ · with currNamespace := n.getPrefix }) <|
    PrettyPrinter.delabCore t (delab := PrettyPrinter.Delaborator.delabForallParamsWithSignature fun binders type =>
      -- Use `declSig` as a data structure so that the binders and type can be put through the sanitizer all together.
      `(declSig| $binders* : $type))
  let sigStx := (sanitizeSyntax sigStx).run' { options := (← getOptions) }
  let sigStx ← PrettyPrinter.parenthesize Parser.Command.declSig.parenthesizer sigStx
  let `(declSig| $binders* : $type) := sigStx
    | throwError "signature pretty printer failure for {n}"
  let args ← binders.mapM fun binder => do
    let fmt ← prettyPrintBinder binder infos
    return Arg.mk fmt (!binder.isOfKind ``Parser.Term.explicitBinder)
  let type ← prettyPrintTermStx type infos
  match ← findDeclarationRanges? n with
  -- TODO: Maybe selection range is more relevant? Figure this out in the future
  | some range =>
    return {
      toNameInfo := { name := n, type, doc := ← getDocString? n},
      args,
      declarationRange := range.range,
      attrs := ← getAllAttributes n
    }
  | none => panic! s!"{n} is a declaration without position"

def Info.ofConstantVal (v : ConstantVal) : MetaM Info := do
  let e := Expr.const v.name (v.levelParams.map mkLevelParam)
  ofTypedName v.name (← inferType e)
end DocGen4.Process
