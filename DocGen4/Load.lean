/-
Copyright (c) 2021 Henrik Böving. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Henrik Böving
-/
import DocGen4.Process

namespace DocGen4

open Lean System IO

def envOfImports (imports : Array Name) : IO Environment := do
  -- needed for modules which use syntax registered with `initialize add_parser_alias ..`
  unsafe Lean.enableInitializersExecution
  importModules (imports.map (Import.mk · false true false)) Options.empty (leakEnv := true) (loadExts := true)

/--
The default heartbeat limit for a documentation analysis run of `load`, in
heartbeats (like the `maxHeartbeats` option; `0` disables the limit).
-/
def defaultMaxHeartbeats : Nat := 100000

/-- The default heartbeat limit for the analysis of a single declaration. -/
def defaultDeclMaxHeartbeats : Nat := 5000

/--
Load a list of modules from the current Lean search path into an `Environment`
to process for documentation.

`maxHeartbeats` is given in heartbeats (like the `maxHeartbeats` option) and
bounds both the whole analysis run and the analysis of a single declaration.
The defaults are `defaultMaxHeartbeats` and `defaultDeclMaxHeartbeats`
respectively.
-/
def load (task : Process.AnalyzeTask) (maxHeartbeats : Option Nat := none) : IO Process.AnalyzerResult := do
  initSearchPath (← findSysroot)
  let env ← envOfImports task.getLoad
  let config := {
    -- `Core.Context.maxHeartbeats` is in whoppers (1 heartbeat = 1000 whoppers)
    maxHeartbeats := (maxHeartbeats.getD defaultMaxHeartbeats) * 1000,
    options :=
      Options.empty
        |>.setBool `pp.tagAppFns true
        |>.setBool `pp.funBinderTypes true
        |>.setBool `debug.skipKernelTC true
        |>.setBool `Elab.async false,
    -- TODO: Figure out whether this could cause some bugs
    fileName := default,
    fileMap := default,
  }

  let declMaxHeartbeats := (maxHeartbeats.getD defaultDeclMaxHeartbeats) * 1000
  Prod.fst <$> Meta.MetaM.toIO (Process.process task declMaxHeartbeats) config { env := env } {} {}

end DocGen4
