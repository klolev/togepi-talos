import TogepiTalos
open Lean Togepi

namespace Tests

def schema : Json := Json.mkObj [
  ("$defs", Json.mkObj [
    ("v1alpha1.Config", Json.mkObj [("properties", Json.mkObj [("version", Json.mkObj [("enum", toJson ["v1alpha1"])])])]),
    ("block.VolumeConfigV1Alpha1", Json.mkObj [("properties", Json.mkObj [("kind", Json.mkObj [("enum", toJson ["VolumeConfig"])])])])]),
  ("oneOf", toJson [Json.mkObj [("$ref", "#/$defs/block.VolumeConfigV1Alpha1")], Json.mkObj [("$ref", "#/$defs/v1alpha1.Config")]])]

#guard (Talos.documents schema).toOption.map (·.map (·.1)) == some ["VolumeConfig", "Config"]
#guard ((Talos.documents schema).toOption.bind (·.lookup "Config")).map (·.getObjValD "required") == some (toJson ["version"])
#guard (Talos.dependencies "~1.12").keys == ["talos", "talos-config"]

structure Config where
  disk : String
  deriving ToJson

def home : Talos.Cluster Config :=
  { name := "home", version := "v1.12.12"
    nodes := {
      "first" := { address := "10.0.0.2", config := { disk := "/dev/sda" }, documents := [Json.mkObj [("kind", "VolumeConfig")]] },
      "second" := { address := "10.0.0.3", role := .worker, config := { disk := "/dev/nvme0n1" } } } }

#guard home.address == some "10.0.0.2"
#guard home.desired.compress ==
  "{\"endpoint\":\"10.0.0.2\",\"kubernetes\":null,\"nodes\":{\"first\":{\"address\":\"10.0.0.2\",\"patch\":[{\"disk\":\"/dev/sda\"},{\"kind\":\"VolumeConfig\"}],\"role\":\"controlplane\"},\"second\":{\"address\":\"10.0.0.3\",\"patch\":[{\"disk\":\"/dev/nvme0n1\"}],\"role\":\"worker\"}},\"version\":\"v1.12.12\"}"

def fleet : Manifest := .of (Talos.talos home (namespaced "web" (pure ())))

#guard fleet.clusters == [{ name := "home", connection := .platform "home" }]
#guard fleet.platforms.map (·.name) == ["home"]
#guard fleet.bundle.objects.map (fun o => (toString o.id, o.cluster.map toString)) == [("Namespace web", some "home")]

#guard Talos.lastTag "Client:\n\tTag:         v1.12.12\nServer:\n\tNODE:        10.0.0.2\n\tTag:         v1.12.11\n" == some "v1.12.11"
#guard Talos.minor "v1.12.12" == "v1.12"
#guard Talos.changes "Dry run summary:\nNo changes.\n" == []
#guard Talos.changes "Config diff:\n--- a\n+++ b\n@@ -7,8 +7,7 @@\n     ca:\n-        crt: LS0tLS1CRUdJTiBDRVJU\n+        zone: a\n-    token: fudcp6.0phqxfwd6yj0r9dd # The token\n+    secretboxEncryptionSecret: Pk\n+    other: QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVo0NTY3ODk=\n" ==
  ["  -        crt: (secret)", "  +        zone: a", "  -    token: (secret)", "  +    secretboxEncryptionSecret: (secret)", "  +    other: (secret)"]

end Tests
