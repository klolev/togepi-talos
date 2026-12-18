import TogepiTalos.Cluster
open Lean Togepi

namespace Talos

structure Talosctl where
  talosconfig : System.FilePath

def Talosctl.output (talosctl : Talosctl) (args : Array String) (insecure := false) : IO IO.Process.Output :=
  IO.Process.output { cmd := "talosctl", args := args ++ if insecure then #[] else #["--talosconfig", talosctl.talosconfig.toString] }

/-- Only the first line: talosctl prints the documents it fails on, secrets included, after it. -/
def firstLine (text : String) : String := ((text.trimAscii.toString.splitOn "\n").headD "").trimAscii.toString

def Talosctl.run (talosctl : Talosctl) (args : Array String) (insecure := false) : IO String := do
  let output ← talosctl.output args insecure
  unless output.exitCode == 0 do
    throw <| .userError s!"talosctl {args[0]!}: {firstLine output.stderr}"
  return output.stdout

def targeting (address : String) : Array String := #["--nodes", address, "--endpoints", address]

def lastTag (output : String) : Option String :=
  ((output.splitOn "\n").filterMap fun line => match (line.trimAscii.toString.splitOn "Tag:") with
    | ["", tag] => some tag.trimAscii.toString
    | _ => none).getLast?

def minor (version : String) : String := ".".intercalate ((version.splitOn ".").take 2)

def Talosctl.of (access : Platform.Access) (cluster : Cluster Config) : IO Talosctl := do
  let .ok talosconfig := access.settings.getObjValAs? String "talosconfig"
    | throw <| .userError s!"add talosconfig: <path> to {cluster.name} in togepi.clusters.yaml: togepi writes it on the first apply and reads it afterwards"
  let talosctl : Talosctl := { talosconfig }
  let some installed := lastTag (← talosctl.run #["version", "--client"] (insecure := true))
    | throw <| .userError "can't tell which talosctl is installed"
  unless minor installed == minor cluster.version do
    throw <| .userError s!"talosctl {installed} is installed, but {cluster.name} runs Talos {cluster.version}: install talosctl {cluster.version}"
  return talosctl

inductive State
  | maintenance
  | running (stage version : String)
  | unreachable (reason : String)

/-- In maintenance mode a node takes any config; afterwards it only answers through the talosconfig. -/
def Talosctl.state (talosctl : Talosctl) (address : String) : IO State := do
  if ← talosctl.talosconfig.pathExists then
    let status ← talosctl.output (#["get", "machinestatus", "--output", "json"] ++ targeting address)
    if status.exitCode == 0 then
      let stage := ((Json.parse status.stdout).toOption.bind fun json =>
        ((json.getObjValD "spec").getObjValAs? String "stage").toOption).getD "unknown"
      let version := (lastTag (← talosctl.run (#["version"] ++ targeting address))).getD "unknown"
      return .running stage version
  let status ← talosctl.output (#["get", "machinestatus", "--insecure", "--output", "json"] ++ targeting address) (insecure := true)
  return if status.exitCode == 0 then .maintenance else .unreachable (firstLine status.stderr)

def installer (cluster : Cluster Config) : String := s!"ghcr.io/siderolabs/installer:{cluster.version}"

/-- The cluster's secrets: read back from a configured control plane, or new when every node is in maintenance mode. -/
def Talosctl.secrets (talosctl : Talosctl) (cluster : Cluster Config) (states : List (String × State))
    (directory : System.FilePath) : IO (System.FilePath × Bool) := do
  let secrets := directory / "secrets.yaml"
  let configured := cluster.controlPlanes.find? fun (name, _) => states.lookup name matches some (.running ..)
  if let some (_, node) := configured then
    let running := directory / "running.yaml"
    IO.FS.writeFile running (← talosctl.run (#["read", "/system/state/config.yaml"] ++ targeting node.address))
    discard <| talosctl.run #["gen", "secrets", "--from-controlplane-config", running.toString, "--output-file", secrets.toString] (insecure := true)
    return (secrets, false)
  if states.any (·.2 matches .running ..) then
    throw <| .userError s!"{cluster.name} has configured nodes, but no configured control plane to read its secrets from"
  discard <| talosctl.run #["gen", "secrets", "--output-file", secrets.toString] (insecure := true)
  return (secrets, true)

def Talosctl.render [ToJson Config] (talosctl : Talosctl) (cluster : Cluster Config) (secrets directory : System.FilePath)
    (name : String) (node : Node Config) : IO System.FilePath := do
  let patch := directory / s!"{name}.patch.yaml"
  let output := directory / s!"{name}.yaml"
  IO.FS.writeFile patch (Json.toYamlDocuments node.patch)
  let some endpoint := cluster.address | throw <| .userError s!"{cluster.name} has no control plane node"
  discard <| talosctl.run (#["gen", "config", cluster.name, s!"https://{endpoint}:6443", "--with-secrets", secrets.toString,
    "--output-types", node.role.name, "--config-patch", s!"@{patch}", "--output", output.toString, "--force",
    "--with-docs=false", "--with-examples=false", "--install-image", installer cluster, "--talos-version", cluster.version]
    ++ (cluster.kubernetes.map (#["--kubernetes-version", ·])).getD #[]) (insecure := true)
  return output

def withWorkspace (action : System.FilePath → IO α) : IO α := do
  let directory ← IO.FS.createTempDir
  try action directory finally IO.FS.removeDirAll directory

def secretKeys : List String := ["key", "crt", "token", "secret", "id", "bootstraptoken"]

def looksEncoded (value : String) : Bool :=
  value.length ≥ 32 && value.toList.all fun c => c.isAlphanum || "+/=".toList.contains c

/-- The dry run's changed lines, with every value that could be a secret left out, since plans are shared. -/
def redacted (line : String) : String :=
  match line.splitOn ": " with
  | field :: value :: rest =>
    let name := String.ofList (field.toList.dropWhile (" +-".toList.contains ·))
    let value := ((": ".intercalate (value :: rest)).splitOn " #").headD ""
    if secretKeys.contains name || name.endsWith "Secret" || looksEncoded value.trimAscii.toString then s!"{field}: (secret)" else line
  | _ => line

def changes (dryRun : String) : List String :=
  if dryRun.contains "No changes." then [] else
    (dryRun.splitOn "\n").filter (fun line => (line.startsWith "+" || line.startsWith "-") && !line.startsWith "+++" && !line.startsWith "---")
      |>.map fun line => s!"  {redacted line}"

def Talosctl.dryRun (talosctl : Talosctl) (file : System.FilePath) (address : String) : IO String := do
  let output ← talosctl.output (#["apply-config", "--dry-run", "--file", file.toString] ++ targeting address)
  unless output.exitCode == 0 do throw <| .userError s!"talosctl apply-config: {firstLine output.stderr}"
  return output.stderr ++ output.stdout

def Cluster.states (talosctl : Talosctl) (cluster : Cluster Config) : IO (List (String × State)) :=
  cluster.nodes.entries.mapM fun (name, node) => return (name, ← talosctl.state node.address)

def Cluster.diff [ToJson Config] (cluster : Cluster Config) (access : Platform.Access) : IO (List String) := do
  let talosctl ← Talosctl.of access cluster
  let states ← cluster.states talosctl
  let unreachable := states.filterMap fun (name, state) => match state with
    | .unreachable reason => some s!"can't reach {name}: {reason}"
    | _ => none
  unless unreachable.isEmpty do return unreachable
  withWorkspace fun directory => do
    let (secrets, _) ← talosctl.secrets cluster states directory
    cluster.nodes.entries.flatMapM fun (name, node) => do
      match states.lookup name with
      | some .maintenance => return [s!"install {name} ({node.address}), which is in maintenance mode"]
      | some (.running _ version) =>
        let upgrade := if version == cluster.version then [] else [s!"upgrade {name} from {version} to {cluster.version}"]
        let file ← talosctl.render cluster secrets directory name node
        let found := changes (← talosctl.dryRun file node.address)
        return upgrade ++ if found.isEmpty then [] else s!"update {name}:" :: found
      | _ => return []

def Talosctl.awaitRunning (talosctl : Talosctl) (name address : String) : IO Unit := do
  let started ← IO.monoMsNow
  repeat
    if let .running stage _ ← talosctl.state address then
      if ["booting", "running"].contains stage then return
    if (← IO.monoMsNow) - started > 30 * 60 * 1000 then
      throw <| .userError s!"{name} didn't come up within 30 minutes of being installed"
    IO.sleep 5000

def Cluster.apply [ToJson Config] (cluster : Cluster Config) (access : Platform.Access) : IO String := do
  let talosctl ← Talosctl.of access cluster
  let states ← cluster.states talosctl
  if let some (name, .unreachable reason) := states.find? (·.2 matches .unreachable _) then
    throw <| .userError s!"can't reach {name}: {reason}"
  withWorkspace fun directory => do
    let (secrets, fresh) ← talosctl.secrets cluster states directory
    let mut report := ""
    if fresh then
      let addresses := cluster.controlPlanes.map (·.2.address)
      discard <| talosctl.run #["gen", "config", cluster.name, s!"https://{(cluster.address).getD ""}:6443", "--with-secrets", secrets.toString,
        "--output-types", "talosconfig", "--output", talosctl.talosconfig.toString, "--force"] (insecure := true)
      discard <| talosctl.run (#["config", "endpoint"] ++ addresses.toArray)
      report := report ++ s!"wrote a new talosconfig to {talosctl.talosconfig}\n"
    let ordered := cluster.controlPlanes ++ cluster.nodes.entries.filter (·.2.role == .worker)
    let mut installed := []
    for (name, node) in ordered do
      let file ← talosctl.render cluster secrets directory name node
      match states.lookup name with
      | some .maintenance =>
        discard <| talosctl.run (#["apply-config", "--insecure", "--file", file.toString] ++ targeting node.address) (insecure := true)
        installed := installed ++ [(name, node)]
        report := report ++ s!"installing {name}\n"
      | some (.running _ version) =>
        unless version == cluster.version do
          discard <| talosctl.run (#["upgrade", "--image", installer cluster] ++ targeting node.address)
          report := report ++ s!"upgraded {name} from {version} to {cluster.version}\n"
        unless (changes (← talosctl.dryRun file node.address)).isEmpty do
          discard <| talosctl.run (#["apply-config", "--file", file.toString] ++ targeting node.address)
          report := report ++ s!"updated {name}\n"
      | _ => pure ()
    for (name, node) in installed do talosctl.awaitRunning name node.address
    if let some (name, node) := cluster.controlPlanes.head? then
      if installed.any (·.1 == name) then
        let bootstrap ← talosctl.output (#["bootstrap"] ++ targeting node.address)
        unless bootstrap.exitCode == 0 || bootstrap.stderr.contains "AlreadyExists" do
          throw <| .userError s!"can't bootstrap etcd on {name}: {firstLine bootstrap.stderr}"
        report := report ++ s!"bootstrapped etcd on {name}\n"
    return report

def Cluster.kubeconfig (cluster : Cluster Config) (access : Platform.Access) : IO (Option String) := do
  let .ok talosconfig := access.settings.getObjValAs? String "talosconfig" | return none
  let some (_, node) := cluster.controlPlanes.head? | return none
  let output ← ({ talosconfig } : Talosctl).output (#["kubeconfig", "-", "--merge=false"] ++ targeting node.address)
  return if output.exitCode == 0 && !output.stdout.isEmpty then some output.stdout else none

def Cluster.platform [ToJson Config] (cluster : Cluster Config) : Platform :=
  { name := cluster.name, desired := cluster.desired, diff := cluster.diff, apply := cluster.apply
    kubeconfig := fun access _ => cluster.kubeconfig access }

/-- A Talos cluster, and the Kubernetes cluster it runs, which `body` declares. -/
def talos [ToJson Config] (cluster : Cluster Config) (body : Builder Unit) : Builder Unit :=
  platform cluster.platform (Togepi.cluster cluster.name body)

end Talos
