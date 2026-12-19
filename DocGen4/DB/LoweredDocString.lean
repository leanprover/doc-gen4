/-
Copyright (c) 2026 Lean FRO, LLC. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DocGen4.LoweredDocString
import DocGen4.DB.VersoDocString

/-!
# Lowered Verso Docstring Serialization

`LoweredDocString` contains no `Dynamic` values, so it is serialized with the generic `Doc.Inline`,
`Doc.Block` and `Doc.Part` instances from `DocGen4.DB.VersoDocString` and the derived instances for
`DocInline`/`DocBlock`. No handler registry is needed. It is stored in the
`declaration_verso_docstrings_lowered` table, next to the raw form in `declaration_verso_docstrings`.
Lowered module docstrings (`LoweredModuleDoc`) are stored in `module_docs_verso_lowered`, next to
their Markdown in `module_docs_markdown`.
-/

namespace DocGen4.DB

open Lean SQLite.Blob

instance : ToBinary LoweredDocString where
  serializer
    | { text, subsections, unknownTypes, preferMarkdown }, b =>
      b |> ToBinary.serializer text |> ToBinary.serializer subsections
        |> ToBinary.serializer unknownTypes |> ToBinary.serializer preferMarkdown

instance : FromBinary LoweredDocString where
  deserializer :=
    .mk <$> FromBinary.deserializer <*> FromBinary.deserializer <*> FromBinary.deserializer
      <*> FromBinary.deserializer

instance : SQLite.QueryParam LoweredDocString := .asBlob

instance : ToBinary LoweredModuleDoc where
  serializer
    | { text, sections, unknownTypes, preferMarkdown }, b =>
      b |> ToBinary.serializer text |> ToBinary.serializer sections
        |> ToBinary.serializer unknownTypes |> ToBinary.serializer preferMarkdown

instance : FromBinary LoweredModuleDoc where
  deserializer :=
    .mk <$> FromBinary.deserializer <*> FromBinary.deserializer <*> FromBinary.deserializer
      <*> FromBinary.deserializer

instance : SQLite.QueryParam LoweredModuleDoc := .asBlob

/--
Names of Verso element types without a native lowering that were encountered while reading lowered
docstrings in this process, with the number of docstrings each occurred in. Reported once at the end
of HTML generation, rather than once per analysis process.
-/
initialize unknownDocElementCounts : IO.Ref (Std.HashMap Name Nat) ← IO.mkRef {}

/-- Records the unknown element types of a docstring that was read for native rendering. -/
def recordUnknownDocElements (doc : LoweredDocString) : IO Unit := do
  unless doc.unknownTypes.isEmpty do
    unknownDocElementCounts.modify fun m =>
      doc.unknownTypes.foldl (init := m) fun m n => m.insert n (m.getD n 0 + 1)

/-- Prints a summary of the unknown element types encountered, if any. -/
def reportUnknownDocElements : IO Unit := do
  let counts ← unknownDocElementCounts.get
  if counts.isEmpty then return
  let lines := counts.toArray.qsort (fun a b => a.1.toString < b.1.toString) |>.map fun (n, k) =>
    s!"  {n} ({k} docstring{if k == 1 then "" else "s"})"
  IO.println <| "WARNING: doc-gen4 has no native rendering for these Verso docstring element \
    types, so their fallback content was rendered instead:\n" ++ "\n".intercalate lines.toList

/-- Decodes a lowered docstring blob, returning `none` (with a warning) if it can't be decoded. -/
def decodeLoweredDocString (blob : ByteArray) : IO (Option LoweredDocString) := do
  match fromBinary blob with
  | .ok doc =>
    recordUnknownDocElements doc
    return some doc
  | .error e =>
    IO.eprintln s!"WARNING: failed to decode a lowered Verso docstring, using its Markdown: {e}"
    return none

/--
Decodes a lowered module docstring blob, returning `none` (with a warning) if it can't be decoded.
-/
def decodeLoweredModuleDoc (blob : ByteArray) : IO (Option LoweredModuleDoc) := do
  match (fromBinary blob : Except String LoweredModuleDoc) with
  | .ok doc =>
    unless doc.unknownTypes.isEmpty do
      unknownDocElementCounts.modify fun m =>
        doc.unknownTypes.foldl (init := m) fun m n => m.insert n (m.getD n 0 + 1)
    return some doc
  | .error e =>
    IO.eprintln s!"WARNING: failed to decode a lowered Verso module docstring, using its Markdown: {e}"
    return none

end DocGen4.DB
