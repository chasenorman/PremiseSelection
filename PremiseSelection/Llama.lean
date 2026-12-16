module

import Lean.Elab.Tactic.Basic

public section

open Lean System

namespace Canonical2

variable (log : String → String → IO Unit)

def daemonHost : String := "127.0.0.1"
def premisePort : Nat := 8766

private def llamaCppRepo : String := "FrederickPu/llama.cpp"
private def llamaCppTag : String := "premise-v15"
private def premiseModelName : String := "premise-selector-v4.36.0"

private def runCommand (cmd : String) (args : Array String) : IO String := do
  let out ← IO.Process.output { cmd, args }
  if out.exitCode ≠ 0 then
    throw <| IO.userError s!"`{cmd}` failed ({out.exitCode}):\n{out.stderr}"
  return out.stdout

private def platformSuffix : String :=
  if System.Platform.isWindows then
    if System.Platform.target.startsWith "aarch64" then "bin-win-cpu-arm64.zip"
    else "bin-win-vulkan-x64.zip"
  else if System.Platform.isOSX then
    if System.Platform.target.startsWith "x86_64" then "bin-macos-x64.tar.gz"
    else "bin-macos-arm64.tar.gz"
  else if System.Platform.target.startsWith "aarch64" then "bin-ubuntu-vulkan-arm64.tar.gz"
  else "bin-ubuntu-vulkan-x64.tar.gz"

private def readProgress (h : IO.FS.Handle) : IO Unit := do
  let mut buf := ""
  while true do
    let chunk ← h.read 256
    if chunk.size = 0 then break
    let parts := (buf ++ String.fromUTF8! chunk).splitOn "\r"
    for p in parts.dropLast do
      if let some n := (p.dropWhile (· = ' ')).takeWhile (· ≠ ' ') |>.toNat? then
        log "progress" (toString n)
    buf := parts.getLastD ""

private def downloadWithProgress (url : String) (dest : FilePath)
    (what : String := dest.fileName.getD dest.toString) : IO Unit := do
  let dir := dest.parent.getD "."
  let part : FilePath := ⟨dest.toString ++ ".part"⟩
  log "status" s!"Downloading {what} to {dir}:"
  let size? : IO (Option UInt64) := do
    try return some (← part.metadata).byteSize catch _ => return none
  let mut last ← size?
  let mut stalled := 5
  while (← part.pathExists) && stalled < 10 do
    IO.sleep 1000
    let now ← size?
    stalled := if now == last then stalled + 1 else 0
    last := now
  if (← dest.pathExists) then
    if (← part.pathExists) then IO.FS.removeFile part
    return
  IO.FS.createDirAll dir
  let child ← IO.Process.spawn {
    cmd := "curl"
    args := #["-fL", "--progress-meter", "--retry", "3", "-C", "-", "-o", part.toString, url]
    stdin := .null
    stdout := .null
    stderr := .piped
  }
  readProgress log child.stderr
  if (← child.wait) ≠ 0 then throw <| IO.userError s!"curl failed: {url}"
  IO.FS.rename part dest
  log "progress" ""
  log "status" ""

private def unpack (archive root : FilePath) : IO Unit := do
  if System.Platform.isWindows then
    let sysRoot := (← IO.getEnv "SystemRoot").getD "C:\\Windows"
    let tar := System.FilePath.mk sysRoot / "System32" / "tar.exe"
    let _ ← runCommand tar.toString #["-xf", archive.toString, "-C", root.toString]
  else
    let _ ← runCommand "tar" #["-xf", archive.toString, "-C", root.toString, "--strip-components=1"]

private def libDir : IO FilePath := do
  let dir := (← IO.currentDir) / ".lake" / "build" / "lib"
  IO.FS.createDirAll dir
  return dir

private def ensureLlama : IO FilePath := do
  let root := (← libDir) / "llama.cpp"
  let exe := root / if System.Platform.isWindows then "llama-server.exe" else "llama-server"
  if ← exe.pathExists then return exe
  let fileName := s!"llama-{llamaCppTag}-{platformSuffix}"
  let archive := root / fileName
  downloadWithProgress log s!"https://github.com/{llamaCppRepo}/releases/download/{llamaCppTag}/{fileName}"
    archive
  unpack archive root
  IO.FS.removeFile archive
  unless ← exe.pathExists do
    throw <| IO.userError s!"{fileName} did not contain {exe.fileName.getD ""}"
  return exe

/-- Download `file` from a Hugging Face repository to `dest`, unless `dest` exists. -/
def ensureModelFile (repo : String) (dest : FilePath) (file := dest.fileName.getD "") : IO Unit := do
  unless ← dest.pathExists do
    downloadWithProgress log s!"https://huggingface.co/{repo}/resolve/main/{file}" dest (what := "model")

def isPortHealthy (port : Nat) : IO Bool := do
  return (← IO.Process.output { cmd := "curl", args := #["-sSf", "--max-time", "1",
    s!"http://{daemonHost}:{port}/health"] }).exitCode = 0

private def powershellLiteral (value : String) : String :=
  "'" ++ value.replace "'" "''" ++ "'"

/-- Unix: `nohup` sets SIGHUP=ignore in the child before exec.
Windows: PowerShell's `Start-Process` detaches the server from Lean. -/
def spawnDaemon (serverArgs : Array String) (port : Nat) : IO Unit := do
  let server ← ensureLlama log
  let cwd := server.parent.getD "."
  let (cmd, args) := if System.Platform.isWindows then
    let quotedArgs := serverArgs.map fun arg => powershellLiteral ("\"" ++ arg ++ "\"")
    let command := s!"Start-Process -FilePath {powershellLiteral server.toString} " ++
      s!"-ArgumentList @({String.intercalate "," quotedArgs.toList}) " ++
      s!"-WorkingDirectory {powershellLiteral cwd.toString} -WindowStyle Hidden"
    ("powershell.exe", #["-NoProfile", "-NonInteractive", "-Command", command])
  else
    ("nohup", #[server.toString] ++ serverArgs)
  let launcher ← IO.Process.spawn {
    cmd, args, cwd := cwd.toString
    stdin := .null, stdout := .null, stderr := .null
  }
  for _ in [:240] do
    if ← isPortHealthy port then return
    if let some code ← launcher.tryWait then
      if code ≠ 0 then throw <| IO.userError s!"{cmd} exited during startup ({code})"
    IO.sleep 500
  throw <| IO.userError s!"{server} did not come up within 120s"

def killDaemon (port : Nat) : IO Unit := do
  if System.Platform.isWindows then
    let _ ← IO.Process.output { cmd := "powershell.exe", args := #["-NoProfile", "-NonInteractive", "-Command",
      s!"Get-NetTCPConnection -LocalPort {port} -State Listen -ErrorAction SilentlyContinue | ForEach-Object \{ Stop-Process -Id $_.OwningProcess -Force }"] }
  else
    let out ← IO.Process.output { cmd := "lsof", args := #["-ti", s!"tcp:{port}", "-sTCP:LISTEN"] }
    for pid in out.stdout.splitOn "\n" do
      unless pid.trimAscii.isEmpty do
        let _ ← IO.Process.output { cmd := "kill", args := #[pid.trimAscii.toString] }
  for _ in [:40] do
    unless ← isPortHealthy port do return
    IO.sleep 250

def premiseCacheRepo : String := "chasenorman/PremiseSelection"
def cacheRelease : String := "v" ++ Lean.versionString

def premiseDb : IO FilePath := return (← libDir) / "premise.db"
def premiseModel : IO FilePath := return (← libDir) / "premise-selector.gguf"

/-- The versions of the downloads in `libDir`, stored there as `version.json`.
`lean` and `packages` identify the precomputed cache that `premise.db` came from. -/
private structure Version where
  lean : String := ""
  packages : Array String := #[]
  model : String := ""
  server : String := ""
deriving FromJson, ToJson, BEq

/-- Delete a download and any partial download of it. -/
private def discard (path : FilePath) : IO Unit := do
  if ← path.isDir then IO.FS.removeDirAll path
  for file in [path, path.addExtension "part"] do
    if ← file.pathExists then IO.FS.removeFile file

private def updateVersion (prebuilt : Bool) : IO Version := do
  let (db, model, file) := (← premiseDb, ← premiseModel, (← libDir) / "version.json")
  let installed : Version ← try IO.ofExcept (Json.parse (← IO.FS.readFile file) >>= fromJson?) catch _ => pure {}
  let mut wanted : Version := { model := premiseModelName, server := llamaCppTag }
  if prebuilt then
    let packages ← try let _ ← findOLean `Mathlib; pure #["mathlib"] catch _ => pure #[]
    wanted := { wanted with lean := Lean.versionString, packages }
  else if installed.model == wanted.model && (← db.pathExists) then
    wanted := { wanted with lean := installed.lean, packages := installed.packages }
  -- `version.json` is written before anything is downloaded, so that a partial download is always of `wanted`.
  if installed != wanted then
    killDaemon premisePort
    if installed.server != wanted.server then discard ((← libDir) / "llama.cpp")
    if installed.model != wanted.model then discard model
    if { installed with server := wanted.server } != wanted then discard db
    IO.FS.writeFile file (toJson wanted).pretty
  return wanted

def startPremiseDaemon (prebuilt : Bool) : IO Unit := do
  let (db, model, wanted) := (← premiseDb, ← premiseModel, ← updateVersion prebuilt)
  if prebuilt && !(← db.pathExists) then
    let asset := if wanted.packages.contains "mathlib" then "mathlib.db" else "lean.db"
    downloadWithProgress log s!"https://github.com/{premiseCacheRepo}/releases/download/{cacheRelease}/{asset}" db
      (what := s!"{asset} for Lean {cacheRelease}")
  ensureModelFile log s!"chasenorman/{premiseModelName}" model s!"{premiseModelName}.gguf"
  if ← isPortHealthy premisePort then return
  let args := #["--premise", "-m", model.toString,
    "--host", daemonHost, "--port", toString premisePort, "--pooling", "mean",
    "--ctx-size", "512", "--index-db", db.toString]
  log "status" "Starting premise server…"
  spawnDaemon log args premisePort
  log "status" ""
