/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Kim Morrison
-/
import Lean.Data.Name

/-!
# Local Module Roots

Interproject linking documents only the modules whose root namespace is listed in
`DOCGEN_LOCAL_MODULE_ROOTS`; every other module is external. `lakefile.lean` cannot import this
module, so it repeats these two definitions.
-/

namespace DocGen4

open Lean

/--
Parses the comma-separated module roots in `DOCGEN_LOCAL_MODULE_ROOTS`. Empty when the variable is
unset, which disables interproject linking: every module is then local.
-/
def getLocalModuleRoots : IO (Array Name) := do
  match ← IO.getEnv "DOCGEN_LOCAL_MODULE_ROOTS" with
  | some s =>
    pure <| s.splitOn "," |>.map (·.trimAscii.copy) |>.filter (! ·.isEmpty) |>.map String.toName |>.toArray
  | none => pure #[]

/--
Whether `mod` is external under the local module roots `roots`: interproject linking is enabled
(`roots` is non-empty) and the root namespace of `mod` is not one of them.
-/
def isExternalModule (roots : Array Name) (mod : Name) : Bool :=
  !roots.isEmpty && !roots.contains mod.getRoot

end DocGen4
