/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Kim Morrison
-/

/-!
# Hover Signatures on Declaration Links

Links to declarations, in signatures and in natively rendered Verso docstrings, can show the target's
signature on hover. The `DOCGEN_LINK_HOVERS` environment variable chooses how:

* `fetch` (the default): the HTML has no hover text. The script `link-hovers.js` fetches the target
  page when the reader hovers over a link, and shows the target's signature in a tooltip. This costs
  nothing in page size, but needs JavaScript and the first hover over each target waits for a fetch.
* `inline`: every such link carries the target's signature in a `title` attribute. This works
  without JavaScript, but on a large project it makes the HTML about a third larger, because the
  signature of a frequently used declaration is repeated on every link to it.
* `table`: each page lists the signatures of the declarations it links to once, in a JSON table, and
  every such link carries its target's position in the table in a `data-sig` attribute. The script
  `signatures.js` turns these into `title` attributes when the page loads. Hovers appear at once,
  and also cover links to other sites, such as a dependency's documentation.
* `none`: no hover signatures.
-/

namespace DocGen4

/-- How declaration links show the signature of their target on hover. -/
inductive LinkHoverMode where
  /-- The script `link-hovers.js` fetches the signature when the reader hovers over a link. -/
  | fetch
  /-- Every link carries the signature in a `title` attribute. -/
  | inline
  /-- Each page has a table of the signatures it links to, applied by `signatures.js`. -/
  | table
  /-- No hover signatures. -/
  | none
deriving Inhabited, BEq, Repr

/--
Reads the link hover mode from the `DOCGEN_LINK_HOVERS` environment variable: `inline`, `table` or
`none`, and `fetch` for anything else, including when it is unset.
-/
def linkHoverMode : IO LinkHoverMode := do
  match (← IO.getEnv "DOCGEN_LINK_HOVERS") with
  | some "inline" => return .inline
  | some "table" => return .table
  | some "none" => return .none
  | _ => return .fetch

/--
Whether the HTML needs the signature of every declaration, including external ones, and the type of
every variable in a signature.
-/
def LinkHoverMode.writesSignatures : LinkHoverMode → Bool
  | .inline | .table => true
  | .fetch | .none => false

end DocGen4
