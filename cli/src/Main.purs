-- | Glassbox.CLI
-- |
-- | The runner that sits beside the printers.
-- |
-- | Everything Glassbox knows how to say about a machine is said by a **pure
-- | function** — `DSL.Print.renderAll`, `Export.StateDiagram.toStateDiagram`,
-- | `Export.PureScript.vocabularyModule`. None of them can write a file, and
-- | that is deliberate: the `glassbox` package must not depend on `effect` or
-- | `node-fs`, because a headless conformance runner and a non-JS backend both
-- | have to be able to run a machine without dragging a filesystem into the
-- | manifest.
-- |
-- | So the IO lives here, in a package nobody depends on, and it is as thin as
-- | it can be: read, parse, hand to a printer, write. Any judgement about what
-- | the output should look like belongs upstream of this module.
module Glassbox.CLI (main) where

import Prelude

import Data.Array (drop, filter, length, mapMaybe, null, sort)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, or)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), indexOf, joinWith, split, splitAt, stripSuffix)
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (error, log)
import Glassbox.Codec.JSON (parseSpec)
import Glassbox.Canonical (canonicalBytes)
import Glassbox.Conformance (printSuite, suiteFor)
import Glassbox.Export.Embed (embedModule)
import Glassbox.DSL.Print (renderAll)
import Glassbox.Edges (EdgeKind(..), defaultOptions, edgesOf)
import Glassbox.Export.StateDiagram (toStateDiagram)
import Glassbox.Run (setConfig, worldFrom)
import Glassbox.Export.PureScript (moduleNameFor, vocabularyModule)
import Glassbox.Lint (explain, lintWith, rejections, warnings)
import Glassbox.Lower.SMT (lowerSmt, tableSmt)
import Glassbox.Lower.TLA (lowerTla, tableTla)
import Glassbox.Spec (ConfigId(..), EventId(..), Spec, StateId(..), Value(..), valueToString)
import Node.Encoding (Encoding(..))
import Node.FS.Perms (permsAll)
import Node.FS.Sync (mkdir', readTextFile, readdir, writeTextFile)
import Node.Path (FilePath, concat)
import Node.Process (argv, setExitCode)

main :: Effect Unit
main = do
  args <- argv
  case drop2 args of
    [ "lint", inDir ] -> lintCmd inDir []
    [ "render-all", inDir, outDir ] -> renderAllCmd inDir outDir
    [ "canonical", inDir ] -> canonicalCmd inDir
    [ "vectors", inDir, outDir ] -> vectorsCmd inDir outDir
    [ "lower", "tla", inDir, outDir ] -> lowerCmd Tla inDir outDir
    [ "lower", "smt", inDir, outDir ] -> lowerCmd Smt inDir outDir
    [ "table", "tla", inDir, outDir ] -> tableCmd Tla inDir outDir
    [ "table", "smt", inDir, outDir ] -> tableCmd Smt inDir outDir
    [ "embed", inDir, outDir, prefix ] -> embedCmd inDir outDir prefix defaultRegenerate
    [ "embed", inDir, outDir, prefix, how ] -> embedCmd inDir outDir prefix how
    [ "vocabulary", inDir, outDir, prefix ] ->
      vocabularyCmd inDir outDir prefix defaultRegenerate
    [ "vocabulary", inDir, outDir, prefix, how ] ->
      vocabularyCmd inDir outDir prefix how
    rest -> withConfig rest

-- | The subcommands that take a config assignment after their fixed arguments.
withConfig :: Array String -> Effect Unit
withConfig rest = case Array.index rest 0, Array.index rest 1, Array.index rest 2 of
  Just "lint", Just inDir, _ -> withAssignment (drop 2 rest) (lintCmd inDir)
  Just "edges", Just inDir, _ -> withAssignment (drop 2 rest) (edgesCmd inDir)
  Just "render-all", Just inDir, Just outDir -> withAssignment (drop 3 rest) (diagramsCmd inDir outDir)
  _, _, _ -> usage

usage :: Effect Unit
usage = do
  error "glassbox-cli — write out what Glassbox prints of a machine"
  error ""
  error "  lint <machines-dir> [config=value ...]"
  error "      the correctness lints. Exit 1 if anything is rejected. With an"
  error "      assignment, the reachability lint takes it as its baseline in place"
  error "      of the declared defaults."
  error ""
  error "  edges <machines-dir> [config=value ...]"
  error "      each machine's derived edge set, under the declared config or the"
  error "      assignment given (facts are always enumerated)."
  error ""
  error "  canonical <machines-dir>"
  error "      each machine's canonical form, the text a machine hash is taken over."
  error "      Byte-identical on every runtime by construction; that is the point."
  error ""
  error "  vectors <machines-dir> <out-dir>"
  error "  lower <tla|smt> <machines-dir> <out-dir>     each machine's rules as a formula"
  error "  table <tla|smt> <machines-dir> <out-dir>     its conformance table, to check that formula against"
  error "      each machine's conformance suite: every (state x event x assignment)"
  error "      and what this runtime answers. Another runtime replays the file."
  error ""
  error "  render-all <machines-dir> <out-dir> [config=value ...]"
  error "      every machine in every candidate syntax (Blocks, Table) and as a state diagram."
  error "      With an assignment, only the state diagram, as <name>.<assignment>.mermaid.txt,"
  error "      for each machine that declares every setting named."
  error ""
  error "  embed <machines-dir> <out-dir> <module-prefix> [regen-command]"
  error "      each machine's artifact verbatim, as a PureScript string, for a host"
  error "      that cannot open a file. An ordinary host should read the file instead."
  error ""
  error "  vocabulary <machines-dir> <out-dir> <module-prefix> [regen-command]"
  error "      each machine's alphabet as a PureScript module of rows."
  error "      regen-command is written into the generated header; give the"
  error "      caller's own command for it, not this one."
  error ""
  error "Invoked as: spago run -p glassbox-cli -- <subcommand> ..."
  setExitCode 1

-- | `node` and the script path occupy the first two slots of argv.
drop2 :: Array String -> Array String
drop2 = drop 2

-- ---------------------------------------------------------------------------

-- | Report every finding for every machine, and fail the process if any
-- | artifact would be refused. Nothing is silent: a machine that passes says
-- | so, because "no output" and "not run" look identical in a build log.
lintCmd :: FilePath -> Assignment -> Effect Unit
lintCmd inDir given = do
  machines <- readMachines inDir
  bad <- traverse report (applicable given machines)
  when (or bad) (setExitCode 1)
  where
  report { name, spec } = do
    let found = lintWith given spec
        no = rejections found
        yes = warnings found
    if null found then do
      log $ name <> ".json  clean"
      pure false
    else do
      log $ name <> ".json  " <> show (length no) <> " rejected, "
        <> show (length yes) <> " warned"
      log (explain found)
      pure (not (null no))

-- | The canonical form of every machine, on stdout, each under its own banner.
-- |
-- | Printed rather than written to files because its consumers are a hash and a
-- | diff between two runtimes, neither of which wants a directory.
canonicalCmd :: FilePath -> Effect Unit
canonicalCmd inDir = do
  machines <- readMachines inDir
  for_ machines \{ name, spec } -> do
    log ("=== " <> name <> " ===")
    log (canonicalBytes spec)

-- | The conformance table of every machine, one file each.
-- |
-- | Written rather than printed, unlike `canonical`, because its consumer is a
-- | test suite in another language that reads a directory — and committed, so
-- | that a change to the runtime shows up as a diff in what it answers before
-- | it shows up as a failure somewhere else.
vectorsCmd :: FilePath -> FilePath -> Effect Unit
vectorsCmd inDir outDir = do
  machines <- readMachines inDir
  ensureDir outDir
  for_ machines \{ name, spec } -> do
    let suite = suiteFor spec
    writeTextFile UTF8 (concat [ outDir, name <> ".json" ]) (printSuite suite)
    log $ name <> ".json  " <> show (length suite.vectors) <> " vectors, "
      <> show (length suite.alarms) <> " alarms"

data Logic = Tla | Smt

-- | Each machine's rules in a logic, one file each. A machine the logic
-- | cannot state is refused by name with every reason, and the process fails:
-- | a lowering that quietly left a rule out would be worse than none.
lowerCmd :: Logic -> FilePath -> FilePath -> Effect Unit
lowerCmd logic inDir outDir = do
  machines <- readMachines inDir
  ensureDir outDir
  for_ machines \{ name, spec } -> do
    let settings = { source: name <> ".json" }
    case logic of
      Tla -> written name (map (\m -> [ Tuple (m.name <> ".tla") m.text ]) (lowerTla settings spec))
      Smt -> written name (map (\text -> [ Tuple (name <> ".machine.smt2") text ]) (lowerSmt settings spec))
  where
  written name = case _ of
    Left problems -> refused "NOT LOWERED" name problems
    Right files -> for_ files \(Tuple file content) -> do
      writeTextFile UTF8 (concat [ outDir, file ]) content
      log $ name <> ".json  ->  " <> concat [ outDir, file ]

-- | Each machine's conformance table in a form the logic's own tool can check
-- | against the lowering: what the interpreter answered, row by row.
tableCmd :: Logic -> FilePath -> FilePath -> Effect Unit
tableCmd logic inDir outDir = do
  machines <- readMachines inDir
  ensureDir outDir
  for_ machines \{ name, spec } -> do
    let
      settings = { source: name <> ".json" }
      suite = suiteFor spec
    case logic of
      Tla -> case tableTla settings spec suite of
        Left problems -> refused "NO TABLE" name problems
        Right m -> do
          writeTextFile UTF8 (concat [ outDir, m.name <> ".tla" ]) m.text
          for_ m.config \config -> writeTextFile UTF8 (concat [ outDir, m.name <> ".cfg" ]) config
          log $ name <> ".json  ->  " <> concat [ outDir, m.name <> ".tla" ] <> "  " <> show (length suite.vectors) <> " rows"
      Smt -> case tableSmt settings spec suite of
        Left problems -> refused "NO TABLE" name problems
        Right text -> do
          writeTextFile UTF8 (concat [ outDir, name <> ".table.smt2" ]) text
          log $ name <> ".json  ->  " <> concat [ outDir, name <> ".table.smt2" ] <> "  " <> show (length suite.vectors) <> " rows"

refused :: String -> String -> Array String -> Effect Unit
refused what name problems = do
  error $ what <> ": " <> name <> ".json"
  for_ problems \problem -> error ("  " <> problem)
  setExitCode 1

renderAllCmd :: FilePath -> FilePath -> Effect Unit
renderAllCmd inDir outDir = do
  machines <- readMachines inDir
  ensureDir outDir
  let
    -- The state diagram is emitted HERE rather than by `Print.renderAll`
    -- because it is derived from the edge set rather than from the Spec, and
    -- because it is an export rather than a syntax — it does not read back.
    --
    -- Until now it was emitted nowhere at all, and that is the whole reason a
    -- fatal bug in it survived: the module's justification is being a second
    -- opinion, and nothing was ever in a position to disagree with it. A
    -- printer with no output on disk is a printer nobody checks.
    diagrams = map
      ( \{ name, spec } -> Tuple (name <> ".mermaid.txt")
          (toStateDiagram spec (edgesOf defaultOptions (worldFrom spec) spec))
      )
      machines
  for_ (renderAll (map (\{ name, spec } -> Tuple name spec) machines) <> diagrams) \(Tuple file content) -> do
    writeTextFile UTF8 (concat [ outDir, file ]) content
    log $ file <> "  " <> show (lines content) <> " lines"

-- | A config assignment from the command line: `deploys=true publishes=false`.
type Assignment = Array (Tuple ConfigId Value)

-- | Parse `key=value` arguments, or say which one is not one and stop.
withAssignment :: Array String -> (Assignment -> Effect Unit) -> Effect Unit
withAssignment args k = case traverse parseSetting args of
  Just given -> k given
  Nothing -> do
    error ("not a config assignment (want key=value): " <> joinWith " " args)
    setExitCode 1
  where
  parseSetting arg = case indexOf (Pattern "=") arg of
    Nothing -> Nothing
    Just i ->
      let { before, after } = splitAt i arg
          raw = Array.drop 1 (split (Pattern "") after)
          text = joinWith "" raw
      in if before == "" then Nothing else Just (Tuple (ConfigId before) (valueOf text))
  valueOf = case _ of
    "true" -> VBoolean true
    "false" -> VBoolean false
    text -> case Number.fromString text of
      Just n -> VNumber n
      Nothing -> VString text

-- | The machines that declare every setting the assignment names. The others
-- | are named and passed over, since an assignment to a setting a machine
-- | does not have would be silently meaningless.
applicable :: Assignment -> Array Machine -> Array Machine
applicable given = filter \{ spec } -> Array.all (\(Tuple k _) -> Array.any (\c -> c.id == k) spec.config) given

assignmentText :: Assignment -> String
assignmentText given = joinWith "," (map (\(Tuple (ConfigId k) v) -> k <> "=" <> valueToString v) given)

-- | Report the machines an assignment passes over.
passedOver :: Assignment -> Array Machine -> Effect Unit
passedOver given machines = for_ machines \{ name, spec } ->
  unless (Array.all (\(Tuple k _) -> Array.any (\c -> c.id == k) spec.config) given) $
    log (name <> ".json  passed over: it does not declare every setting in " <> assignmentText given)

-- | The state diagram under an assignment, one file per machine that takes it.
diagramsCmd :: FilePath -> FilePath -> Assignment -> Effect Unit
diagramsCmd inDir outDir given = do
  machines <- readMachines inDir
  ensureDir outDir
  passedOver given machines
  let chosen = applicable given machines
  when (null chosen) (setExitCode 1)
  for_ chosen \{ name, spec } -> do
    let
      world = foldl (\w (Tuple k v) -> setConfig k v w) (worldFrom spec) given
      file = name <> "." <> assignmentText given <> ".mermaid.txt"
      content = toStateDiagram spec (edgesOf defaultOptions world spec)
    writeTextFile UTF8 (concat [ outDir, file ]) content
    log $ file <> "  " <> show (lines content) <> " lines"

-- | The derived edge set, one line per edge, under the declared config or the
-- | assignment given.
edgesCmd :: FilePath -> Assignment -> Effect Unit
edgesCmd inDir given = do
  machines <- readMachines inDir
  passedOver given machines
  for_ (applicable given machines) \{ name, spec } -> do
    let world = foldl (\w (Tuple k v) -> setConfig k v w) (worldFrom spec) given
    log ("=== " <> name <> (if null given then "" else "  " <> assignmentText given) <> " ===")
    for_ (edgesOf defaultOptions world spec) \e ->
      log ("  " <> stateText e.from <> " -> " <> stateText e.to <> "  " <> kindText e.kind <> "  "
        <> joinWith ", " (map eventText e.events))
  where
  stateText (StateId s) = s
  eventText (EventId e) = e
  kindText = case _ of
    OnEvent -> "on"
    OnDeadline -> "after"
    OnRefusal -> "refused"

defaultRegenerate :: String
defaultRegenerate = "spago run -p glassbox-cli -- vocabulary <machines> <out> <prefix>"

-- | The artifact itself, as a module, for the hosts that cannot read a file.
-- |
-- | Reads the file TWICE and deliberately: once through `readMachines`, which
-- | decodes it, so a machine that does not parse is rejected here rather than
-- | embedded and rejected later on somebody else's runtime; and once raw, so
-- | what gets embedded is the file rather than the codec's understanding of it.
embedCmd :: FilePath -> FilePath -> String -> String -> Effect Unit
embedCmd inDir outDir prefix how = do
  machines <- readMachines inDir
  ensureDir outDir
  for_ machines \{ name, spec } -> do
    artifact <- readTextFile UTF8 (concat [ inDir, name <> ".json" ])
    let
      file = moduleNameFor spec <> "Source.purs"
      content = embedModule
        { moduleName: prefix <> "." <> moduleNameFor spec <> "Source"
        , source: lastSegment inDir <> "/" <> name <> ".json"
        , regenerate: how
        , artifact
        }
    writeTextFile UTF8 (concat [ outDir, file ]) content
    log $ name <> ".json  ->  " <> concat [ outDir, file ]

vocabularyCmd :: FilePath -> FilePath -> String -> String -> Effect Unit
vocabularyCmd inDir outDir prefix how = do
  machines <- readMachines inDir
  ensureDir outDir
  for_ machines \{ name, spec } -> do
    let
      settings =
        { modulePrefix: prefix
        -- The last segment only. A generated file is committed, so it must not
        -- record where on somebody's disk the tool happened to be run from.
        , sourcePath: lastSegment inDir <> "/" <> name <> ".json"
        , regenerateWith: how
        }
      Tuple file content = vocabularyModule settings spec
    writeTextFile UTF8 (concat [ outDir, file ]) content
    log $ name <> ".json  ->  " <> concat [ outDir, file ]

-- ---------------------------------------------------------------------------

type Machine = { name :: String, spec :: Spec }

-- | Every `*.json` in a directory, decoded through the real codec.
-- |
-- | Decoding rather than reading the JSON directly is the point: a tool that
-- | parsed the file its own way could describe a machine the runtime would
-- | reject. This one can only emit what Glassbox itself accepts.
readMachines :: FilePath -> Effect (Array Machine)
readMachines dir = do
  entries <- readdir dir
  let names = sort (filter (_ /= "") (map basename entries))
  results <- traverse decode names
  pure (concatJust results)
  where
  basename entry = case stripSuffix (Pattern ".json") entry of
    Just n -> n
    Nothing -> ""

  decode name = do
    source <- readTextFile UTF8 (concat [ dir, name <> ".json" ])
    case parseSpec source of
      Left err -> do
        error $ "!! " <> name <> ".json: " <> err
        setExitCode 1
        pure Nothing
      Right spec -> pure (Just { name, spec })

concatJust :: forall a. Array (Maybe a) -> Array a
concatJust = mapMaybe identity

lastSegment :: FilePath -> String
lastSegment path = case Array.last (filter (_ /= "") (split (Pattern "/") path)) of
  Just seg -> seg
  Nothing -> path

ensureDir :: FilePath -> Effect Unit
ensureDir dir = mkdir' dir { recursive: true, mode: permsAll }

lines :: String -> Int
lines s = Array.length (split (Pattern "\n") s) - 1
