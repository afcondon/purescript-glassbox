-- | Glassbox.CLI.Ensemble
-- |
-- | The `ensemble` subcommands: lint one, print it as text or JSON, run it
-- | over a population with the population's dry host, and lower it to TLA+.
-- | As thin as the machine subcommands: read, decode, hand to a pure
-- | function, write.
module Glassbox.CLI.Ensemble
  ( ensembleCmd
  , readEnsemble
  , traceText
  ) where

import Prelude

import Data.Array (length, null)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, foldl, lookup)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), joinWith, split, stripSuffix)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (error, log)
import Glassbox.CLI.Read (readMachines)
import Glassbox.Ensemble (Ensemble, InstanceId(..), machinesFor)
import Glassbox.Ensemble.Codec (Population, groundAfter, parseEnsemble, parsePopulation, printEnsemblePretty)
import Data.Set as Set
import Glassbox.Ensemble.Lint (checkGround, checkScript, lintAll)
import Glassbox.Ensemble.Lower.TLA (lowerEnsembleTla)
import Glassbox.Ensemble.Run (Cause(..), Ending(..), Joint, Line, causeText, injectWith, seat, settleWatching, statesOf)
import Glassbox.Ensemble.Text (parseText, printText)
import Glassbox.Lint (explain, rejections, warnings)
import Glassbox.Spec (CommandId(..), EventId(..), Outcome(..), RefusalId(..), StateId(..))
import Node.Encoding (Encoding(..))
import Node.FS.Perms (permsAll)
import Node.FS.Sync (mkdir', readTextFile, writeTextFile)
import Node.Path (FilePath, concat)
import Node.Process (setExitCode)

ensembleCmd :: Array String -> Effect Unit
ensembleCmd = case _ of
  [ "lint", file, dir ] -> lintCmd file dir
  [ "text", file ] -> withEnsemble file \e -> log (CodeUnits.dropRight 1 (printText e))
  [ "json", file ] -> withEnsemble file \e -> log (printEnsemblePretty e)
  [ "run", file, dir, population ] -> runCmd file dir population false
  [ "run", file, dir, population, "--events" ] -> runCmd file dir population true
  [ "lower", "tla", file, dir, population, outDir ] -> lowerCmd file dir population outDir
  _ -> do
    error "ensemble lint|text|json|run|lower tla ... (see the usage of glassbox-cli)"
    setExitCode 1

-- | A `.ensemble` file is the text form; anything else is read as JSON.
readEnsemble :: FilePath -> Effect (Either String Ensemble)
readEnsemble file = do
  source <- readTextFile UTF8 file
  pure case stripSuffix (Pattern ".ensemble") file of
    Just _ -> parseText source
    Nothing -> parseEnsemble source

withEnsemble :: FilePath -> (Ensemble -> Effect Unit) -> Effect Unit
withEnsemble file k = readEnsemble file >>= case _ of
  Left err -> do
    error ("!! " <> file <> ": " <> err)
    setExitCode 1
  Right e -> k e

-- | Every machine the roles name, on its own, then the ensemble. Exit 1 if
-- | anything is rejected; nothing is silent.
lintCmd :: FilePath -> FilePath -> Effect Unit
lintCmd file dir = withEnsemble file \ensemble -> do
  machines <- readMachines dir
  let specs = map _.spec machines
  for_ (lintAll ensemble specs) \(Tuple name found) ->
    if null found then log (name <> "  clean")
    else do
      log (name <> "  " <> show (length (rejections found)) <> " rejected, " <> show (length (warnings found)) <> " warned")
      log (explain found)
      unless (null (rejections found)) (setExitCode 1)

withPopulation :: FilePath -> (Population -> Effect Unit) -> Effect Unit
withPopulation file k = do
  source <- readTextFile UTF8 file
  case parsePopulation source of
    Left err -> do
      error ("!! " <> file <> ": " <> err)
      setExitCode 1
    Right p -> k p

-- | Seat the population, settle, then put in each scripted event and settle
-- | again. The host is the population's dry host: each command is answered
-- | from its `answers`, and an `until` pair fact stops holding once its
-- | command has been performed.
runCmd :: FilePath -> FilePath -> FilePath -> Boolean -> Effect Unit
runCmd file dir populationFile events = withEnsemble file \ensemble -> withPopulation populationFile \population -> do
  machines <- readMachines dir
  case machinesFor ensemble (map _.spec machines) of
    Left problems -> do
      for_ problems \p -> error ("!! " <> p)
      setExitCode 1
    Right resolved -> do
      let
        groundOf performed = groundAfter population performed
        problems = checkGround ensemble (groundOf Set.empty) <> checkScript ensemble population
      if not (null problems) then do
        for_ problems \p -> error ("!! " <> p)
        setExitCode 1
      else do
        let
          perform performed line = Tuple (Set.insert (Tuple line.instance line.command) performed) (lookup line.command population.host.answers)
          seats = Array.mapMaybe (\i -> map (Tuple i.id) i.seat) population.instances
          step acc next = case acc of
            Rested { joint, host } -> settleWatching ensemble resolved groundOf perform 10000 host (next joint)
            ended -> ended
          result = foldl step (Rested { joint: seat ensemble resolved (groundOf Set.empty) seats, host: Set.empty })
            ([ identity ] <> map (\s -> injectWith s.instance s.event s.set) population.script)
        case result of
          Rested { joint } -> log (traceText events joint)
          OutOfFuel { joint } -> do
            log (traceText events joint)
            error "!! the ripple did not come to rest within 10000 commands"
            setExitCode 1
          Cycled { joint } cycle -> do
            log (traceText events joint)
            error ("!! the run does not come to rest: lines #" <> show cycle.first <> " to #" <> show cycle.last
              <> " repeat for ever (the joint state before them recurs). Instances: "
              <> joinWith ", " (map unInstance cycle.instances) <> ". Commands: " <> joinWith ", " (map unCommand cycle.commands))
            setExitCode 1

-- | The plan, as the dry run printed it: every command in the order emitted,
-- | what caused it, and what its guard read. With `events`, every delivery
-- | first.
traceText :: Boolean -> Joint -> String
traceText events joint = joinWith "\n" (eventLines <> [ "PLAN:", "" ] <> map line joint.trace <> [ "", "AT REST:" ] <> map rest (statesOf joint))
  where
  eventLines = if events then [ "EVENTS:", "" ] <> map note joint.notes <> [ "" ] else []
  note n = "  " <> pad 28 (unInstance n.instance) <> " " <> unEvent n.event
    <> maybe "" (\s -> " from " <> unInstance s) n.sender
    <> "  (" <> causeText n.cause <> ")  in " <> unState n.from <> ": " <> outcomeText n.outcome
    <> (if n.held then ", held" else "")
  outcomeText = case _ of
    Move s -> "-> " <> unState s
    Stay -> "stays"
    Refuse (RefusalId r) -> "refused " <> r
  line (l :: Line) =
    "  #" <> pad 2 (show l.number) <> "  " <> pad 28 (unInstance l.instance) <> " " <> pad 17 (unCommand l.command) <> " "
      <> (case l.cause of
        Seated -> "seated"
        After n -> "after #" <> show n <> maybe "" (\v -> ", on " <> unEvent v.event <> maybe "" (\s -> " from " <> unInstance s) v.sender) l.via
        Injected -> "injected" <> maybe "" (\v -> ", on " <> unEvent v.event) l.via)
      <> readsText l
  readsText l =
    let
      causes = Array.nub (Array.sort (Array.mapMaybe after (Array.concatMap _.from l.reads)))
      after r = case r.cause of
        After n | Just (After n) /= Just l.cause -> Just n
        _ -> Nothing
    in
      if null causes then "" else "; its guard read state left by " <> joinWith ", " (map (\n -> "#" <> show n) causes)
  rest (Tuple i s) = "  " <> pad 28 (unInstance i) <> " " <> unState s
  pad n s = s <> CodeUnits.fromCharArray (Array.replicate (n - CodeUnits.length s) ' ')

lowerCmd :: FilePath -> FilePath -> FilePath -> FilePath -> Effect Unit
lowerCmd file dir populationFile outDir = withEnsemble file \ensemble -> withPopulation populationFile \population -> do
  machines <- readMachines dir
  case lowerEnsembleTla { source: lastSegment file <> " and " <> lastSegment populationFile } ensemble (map _.spec machines) population of
    Left problems -> do
      error ("NOT LOWERED: " <> file)
      for_ problems \p -> error ("  " <> p)
      setExitCode 1
    Right modules -> do
      mkdir' outDir { recursive: true, mode: permsAll }
      for_ modules \m -> do
        writeTextFile UTF8 (concat [ outDir, m.name <> ".tla" ]) m.text
        for_ m.config \c -> writeTextFile UTF8 (concat [ outDir, m.name <> ".cfg" ]) c
        log (file <> "  ->  " <> concat [ outDir, m.name <> ".tla" ])

-- | The file's own name, not where on somebody's disk it was: a generated
-- | file is committed.
lastSegment :: FilePath -> String
lastSegment path = case Array.last (Array.filter (_ /= "") (split (Pattern "/") path)) of
  Just seg -> seg
  Nothing -> path

unInstance :: InstanceId -> String
unInstance (InstanceId i) = i

unEvent :: EventId -> String
unEvent (EventId e) = e

unState :: StateId -> String
unState (StateId s) = s

unCommand :: CommandId -> String
unCommand (CommandId c) = c
