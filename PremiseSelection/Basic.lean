module

public meta import Lean.LibrarySuggestions.Basic
public meta import PremiseSelection.Llama
public meta import Lake.Build.Trace
public meta import PremiseSelection.Util
public meta import Lean.Widget.UserWidget
public meta import Lean.Elab.Tactic.BuiltinTactic

open Lean Meta System Elab Tactic Server RequestM LibrarySuggestions Canonical2

namespace PremiseSelection

public meta section

register_option premiseSelection.downloadCache : Bool := {
  defValue := true
  descr := "Download a precomputed embedding cache for Mathlib and Init."
}

deriving instance FromJson for Suggestion

run_cmd
  for module in #[
    "Aesop", "Auto", "Cli", "CodeAction", "cvc5", "DocGen4", "Duper", "Hammer", "ImportGraph", "Lake", "Lean",
    "LeanSearchClient", "Linter", "Mathport", "MD4Lean", "Plausible", "ProofWidgets", "Qq", "QuerySMT", "Smt",
    "Tactic", "TacticExtra", "Test", "Testing", "UnicodeBasic", "Util", "Canonical", "PremiseSelection"
  ] do
    modifyEnv fun env => moduleDenyListExt.addEntry env module

run_cmd
  for name in #["Lean", "Lake", "Qq"] do
    modifyEnv fun env => nameDenyListExt.addEntry env name

structure Premise where
  name: Name
  decl: String
deriving ToJson

private def getModuleVersionToken (mod : Name) : IO String := do
  let path ← findOLean mod
  let hash ← Lake.Hash.load? (FilePath.mk <| path.toString ++ ".hash")
  return (← hash.getDM (Lake.computeBinFileHash path)).hex

private def curl (path : String) (data : Json) (method := "POST") : IO String := do
  let url := s!"http://{daemonHost}:{premisePort}{path}"
  let out ← IO.Process.output {
    cmd := "curl"
    args := #["-sS", "-X", method, "--header", "Content-Type: application/json", "--data", "@-", url]
  } (some data.compress)
  if out.exitCode ≠ 0 then
    throw <| IO.userError s!"curl to {url} failed:\n{out.stderr}"
  return out.stdout

private def request {α} [FromJson α] (path : String) (data : Json) : IO α := do
  IO.ofExcept (Json.parse (← curl path data) >>= fromJson?)

private def setConfig (db model : FilePath) : IO Unit := do
  let _ ← curl "/config" (Json.mkObj [
    ("index", toJson db.toString),
    ("model", toJson model.toString)]) (method := "PUT")

private def getCachedModuleVersionTokens (mods : Array Name) : IO (Array (Option String)) :=
  request "/version" (Json.mkObj [("modules", toJson (mods.map (·.toString)))])

private def cacheModule (mod : Name) (declarations : Array Premise) (token : String) : IO Unit := do
  let _ ← curl "/cache" (Json.mkObj [
    ("module", toJson mod.toString),
    ("declarations", toJson declarations),
    ("token", toJson token)])

private def selectPremises (modules : Array Name) (declarations : Array Premise)
    (goal : String) (k : Nat) : IO (Array Suggestion) :=
  request "/select" (Json.mkObj [
    ("modules", toJson (modules.map (·.toString))),
    ("declarations", toJson declarations),
    ("goal", toJson goal),
    ("k", toJson k)])

def getKind (cinfo : ConstantInfo) : MetaM String := do
  let env ← getEnv
  return match cinfo with
    | .axiomInfo _  => "axiom"
    | .thmInfo _    => "theorem"
    | .opaqueInfo _ => "opaque"
    | .defnInfo i   => if isInstanceCore env i.name then "instance" else "def"
    | .inductInfo i =>
      if isClass env i.name then "class"
      else if isStructure env i.name then "structure"
      else "inductive"
    | .ctorInfo _ | .recInfo _ | .quotInfo _ => "def"

def toPremise (name : Name) : MetaM (Option Premise) := do
  if isDeniedPremise (← getEnv) name then return none
  withCurrHeartbeats do try
    let kind ← getKind (← getConstInfo name)
    let ⟨fmt, _⟩ ← PrettyPrinter.ppSignature name
    let docPrefix := match ← findSimpleDocString? (← getEnv) name with
      | some doc => "/-- " ++ doc.dropSuffix " " ++ " -/\n"
      | none => ""
    return some ⟨name, docPrefix ++ kind ++ " " ++ fmt.pretty 1000000000⟩
  catch _ => return none

def roundtrip (opts : Options) : Options := opts |>
  (pp.proofs.set · false) |> (pp.analyze.trustSubtypeMk.set · false) |>
  (pp.analyze.set · true) |> (pp.analyze.trustOfScientific.set · false) |>
  (pp.analyze.trustOfNat.set · false) |> (pp.motives.all.set · true) |>
  (pp.coercions.types.set · true) |> (pp.unicode.fun.set · true) |>
  (pp.funBinderTypes.set · true) |> (pp.piBinderNames.set · true) |>
  (pp.notation.set · false) |> (pp.fullNames.set · true)

def select (log : String → String → IO Unit) (goal : MVarId) (config : LibrarySuggestions.Config) :
    MetaM (Array Suggestion) := withOptions roundtrip do
  startPremiseDaemon log (← premiseSelection.downloadCache.getM)
  setConfig (← premiseDb) (← premiseModel)
  let env ← getEnv
  let mut mods := env.allImportedModuleNames.filter (!isDeniedModule env ·)
  if config.caller == some "grind" then
    mods := mods.filter fun mod => !Grind.isGrindAnnotatedModule env (env.getModuleIdx? mod).get!
  let cached ← getCachedModuleVersionTokens mods
  let tokens ← mods.mapM (getModuleVersionToken ·)
  let stale := (mods.zip (cached.zip tokens)).filterMap fun (mod, cached, token) =>
    if cached == token then none else some (mod, token)
  if (← premiseSelection.downloadCache.getM) && stale.any fun (name, _) => name.getRoot == `Mathlib || name.getRoot == `Init then
    let marker : FilePath := ⟨(← premiseDb).toString ++ ".version"⟩
    let installed ← try pure (← IO.FS.readFile marker).trimAscii.toString catch _ => pure "none"
    throwError s!"The Lean version does not match the cache ({installed}).\n\
                  Please ensure the Mathlib version matches the PremiseSelection version ({cacheRelease}), \n\
                  and clear the cache with `lake clean`.\n\
                  To override and locally embed your Mathlib version, please use the following command:\n\
                  `set_option premiseSelection.downloadCache false`."
  for h : i in [:stale.size] do
    let (mod, token) := stale[i]
    log "status" s!"Embedding {mod} ({i + 1}/{stale.size}):"
    log "progress" (toString (100 * i / stale.size))
    let decls := env.header.moduleData[(env.getModuleIdx? mod).get!]!.constNames
    cacheModule mod (← decls.filterMapM toPremise) token
  unless stale.isEmpty do
    log "progress" ""
  log "status" "Selecting premises…"
  let decls := env.constants.foldStage2 (fun _ => ·.push ·) #[]
  let premises ← decls.filterMapM toPremise
  let goal ← Meta.ppGoal goal
  let suggestions ← selectPremises mods premises goal.pretty config.maxSuggestions
  log "status" ""
  suggestions.filterM (config.filter ·.name)

@[library_suggestions] def premiseSelector : Selector := fun goal config =>
  select (fun _ _ => pure ()) goal config

structure WidgetPremise where
  score : Float
  decl : WithRpcRef MessageData
deriving RpcEncodable

abbrev PremisesTask := Task (Except IO.Error (Array WidgetPremise))

instance : TypeName PremisesTask := unsafe (.mk _ ``PremisesTask)

structure PremisesProps where
  task : WithRpcRef PremisesTask
  pipe : WithRpcRef Canonical2.Pipe
deriving RpcEncodable

private def widgetPremises (log : String → String → IO Unit) (goal : MVarId) (k : Nat) :
    MetaM (MetaTask (Array WidgetPremise)) := MetaM.toTask do
  let mdc := MessageDataContext.mk (← getEnv) (← getMCtx) (← getLCtx) (← getOptions)
  (← select log goal { maxSuggestions := k }).mapM fun s => return {
    score := s.score, decl := ← WithRpcRef.mk (MessageData.withContext mdc (.ofConstName s.name)) }

private def premisesTask (pipe : Canonical2.Pipe) (goal : MVarId) (k? : Option Nat) :
    MetaM (WithRpcRef PremisesTask) := do
  let task ← goal.withContext (widgetPremises pipe.log goal (k?.getD 20))
  WithRpcRef.mk (task.task.map (sync := true) (·.map (·.1)))

structure WithPremisesProps where
  k? : Option Nat
  pipe : WithRpcRef Canonical2.Pipe
deriving RpcEncodable

structure PremisesAtParams extends WithPremisesProps where
  goal : Widget.InteractiveGoal
deriving RpcEncodable

@[server_rpc_method]
def premisesAt (p : PremisesAtParams) : RequestM (RequestTask (WithRpcRef PremisesTask)) :=
  asTask do p.goal.ctx.val.runMetaM {} (premisesTask p.pipe.val p.goal.mvarId p.k?)

@[server_rpc_method]
def getPremises (task : WithRpcRef PremisesTask) : RequestM (RequestTask (Array WidgetPremise)) :=
  asTask (IO.ofExcept task.val.get)

@[widget_module]
def premisesWidget : Widget.Module where
  javascript := include_str "include/premises.js"

/-- Select relevant constants from the imported library modules. -/
syntax (name := premisesTac) "premises" (ppSpace num)? : tactic

elab_rules : tactic
  | `(tactic| premises $[$k?]?) => do
    let pipe : Canonical2.Pipe ← Std.Channel.Sync.new
    let goal ← getMainGoal
    let props : PremisesProps := {
      task := ← premisesTask pipe goal (k?.map (·.getNat))
      pipe := ← WithRpcRef.mk pipe }
    Widget.savePanelWidgetInfo (hash premisesWidget.javascript) (← getRef)
      (props := RpcEncodable.rpcEncode props)
    goal.admit
    Lean.logInfoAt (← getRef) ""

/-- Show `premises` for the main goal at every step of the nested tactic script. -/
syntax (name := withPremisesTac) "with_premises" (ppSpace num)? tacticSeq : tactic

elab_rules : tactic
  | `(tactic| with_premises $[$k?]? $seq) => do
    let props : WithPremisesProps := {
      k? := k?.map (·.getNat), pipe := ← WithRpcRef.mk (← Std.Channel.Sync.new) }
    Widget.savePanelWidgetInfo (hash premisesWidget.javascript) (← getRef)
      (props := RpcEncodable.rpcEncode props)
    evalTacticSeq seq

/-- `by' tacs` is short for `by with_premises tacs`. -/
macro "by'" t:tacticSeq : term => do
  let tac ← `(tactic| with_premises $t:tacticSeq)
  `(by $(⟨tac.raw.setInfo (.fromRef (← getRef) (canonical := true))⟩):tactic)
