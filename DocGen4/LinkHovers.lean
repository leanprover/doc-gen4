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
* `none`: no hover signatures.
-/

namespace DocGen4

/-- How declaration links show the signature of their target on hover. -/
inductive LinkHoverMode where
  /-- The script `link-hovers.js` fetches the signature when the reader hovers over a link. -/
  | fetch
  /-- Every link carries the signature in a `title` attribute. -/
  | inline
  /-- No hover signatures. -/
  | none
deriving Inhabited, BEq, Repr

/--
Reads the link hover mode from the `DOCGEN_LINK_HOVERS` environment variable: `inline` or `none`,
and `fetch` for anything else, including when it is unset.
-/
def linkHoverMode : IO LinkHoverMode := do
  match (← IO.getEnv "DOCGEN_LINK_HOVERS") with
  | some "inline" => return .inline
  | some "none" => return .none
  | _ => return .fetch

end DocGen4
