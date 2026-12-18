import Togepi
open Lean Togepi

namespace Talos

def schemaUrl (version : String) : String :=
  s!"https://raw.githubusercontent.com/siderolabs/talos/refs/tags/{version}/pkg/machinery/config/schemas/config.schema.json"

/-- Talos's config documents, named after their kind; the main document is `Config`. -/
def documents (schema : Json) : Except String (List (String × Json)) := do
  let .arr references ← schema.getObjVal? "oneOf" | throw "the Talos config schema lists no documents"
  references.toList.mapM fun reference => do
    let definition := ((← reference.getObjValAs? String "$ref").drop "#/$defs/".length).toString
    let document ← (← schema.getObjVal? "$defs").getObjVal? definition
    match ((document.getObjValD "properties").getObjValD "kind").getObjValAs? (List String) "enum" with
    | .ok [kind] => return (kind, document)
    | _ => return ("Config", document.setObjVal! "required" (toJson ["version"]))

/-- Pins a Talos release, and turns its config schema into types in `Vendor.TalosConfig`. -/
def dependencies (version : Version) : KeyMap Dependency :=
  { "talos" := { version, source := .github "siderolabs/talos" },
    "talos-config" := { version := .follows "talos", source := .url fun release => [schemaUrl release.version]
                        types := some documents } }

end Talos
