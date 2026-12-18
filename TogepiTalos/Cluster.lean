import Togepi
open Lean Togepi

namespace Talos

inductive Role
  | controlPlane
  | worker
  deriving DecidableEq, Repr

def Role.name : Role → String
  | .controlPlane => "controlplane"
  | .worker => "worker"

/-- A machine, and what its Talos config changes from the one Talos generates for its role. -/
structure Node (Config : Type) where
  address : String
  role : Role := .controlPlane
  config : Config
  /-- Further config documents, such as `toJson ({ name := "EPHEMERAL" } : VolumeConfig)`. -/
  documents : List Json := []

structure Cluster (Config : Type) where
  name : String
  /-- The Talos release every node runs, such as `Vendor.Talos.version`. -/
  version : String
  /-- The address Kubernetes's API is served at; the first control plane node's by default. -/
  endpoint : Option String := none
  kubernetes : Option String := none
  nodes : KeyMap (Node Config)

def Cluster.controlPlanes (cluster : Cluster Config) : List (String × Node Config) :=
  cluster.nodes.entries.filter (·.2.role == .controlPlane)

def Cluster.address (cluster : Cluster Config) : Option String :=
  cluster.endpoint <|> (cluster.controlPlanes.head?.map (·.2.address))

def Node.patch [ToJson Config] (node : Node Config) : List Json := toJson node.config :: node.documents

def Cluster.desired [ToJson Config] (cluster : Cluster Config) : Json :=
  Json.mkObj
    [ ("version", cluster.version), ("endpoint", toJson cluster.address), ("kubernetes", toJson cluster.kubernetes)
    , ("nodes", Json.mkObj <| cluster.nodes.entries.map fun (name, node) => (name, Json.mkObj
        [("address", node.address), ("role", node.role.name), ("patch", toJson node.patch)])) ]

end Talos
