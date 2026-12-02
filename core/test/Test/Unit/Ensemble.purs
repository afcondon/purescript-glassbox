-- | Test.Unit.Ensemble
-- |
-- | The ensemble (`glassbox-composition.md`, Part B), held to its design note:
-- | the boiler the README called impossible, run from files alone; the text
-- | and JSON forms round-tripping; the ordering rule; holding; the exact
-- | trace; the lints; the alphabet pinned at boot.
module Test.Unit.Ensemble
  ( ensembleUnits
  ) where

import Prelude

import Data.Array (all, any, find, length, null, reverse)
import Data.Either (Either(..))
import Data.Foldable (foldl, lookup)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Glassbox.Codec.JSON (parseSpec)
import Glassbox.Ensemble (Direction(..), Ensemble, InstanceId(..), Machines, RelationId(..), RoleId(..), machinesFor)
import Glassbox.Ensemble.Codec (Population, decodeEnsemble, encodeEnsemble, groundAt, parsePopulation)
import Glassbox.Ensemble.Lint (checkGround, lintEnsemble, reportRoles)
import Glassbox.Ensemble.Lower.TLA (lowerEnsembleTla)
import Glassbox.Ensemble.Run (Cause(..), Joint, Line, injectWith, seat, settle, stateOf)
import Glassbox.Ensemble.Text (parseText, printText)
import Glassbox.Host (agrees)
import Glassbox.Lint (rejections, warnings)
import Glassbox.Spec (CommandId(..), EventId(..), FactId(..), RefusalId(..), Spec, StateId(..))
import Node.Encoding (Encoding(..))
import Node.FS.Sync (exists, readTextFile)
import Test.Harness (check, section)
import Type.Proxy (Proxy(..))

readFrom :: String -> String -> Effect String
readFrom dir name = do
  let local = dir <> "/" <> name
  here <- exists local
  readTextFile UTF8 (if here then local else "core/" <> local)

type Boiler =
  { ensemble :: Ensemble
  , specs :: Array Spec
  , machines :: Machines
  , population :: Population
  }

loadBoiler :: Effect (Either String Boiler)
loadBoiler = do
  text <- readFrom "ensembles" "boiler.ensemble"
  pop <- readFrom "ensembles" "boiler.population.json"
  heating <- readFrom "machines" "heating.json"
  water <- readFrom "machines" "hot-water.json"
  burner <- readFrom "machines" "burner.json"
  pure do
    ensemble <- parseText text
    specs <- traverseSpecs [ heating, water, burner ]
    machines <- case machinesFor ensemble specs of
      Left problems -> Left (show problems)
      Right m -> Right m
    population <- parsePopulation pop
    pure { ensemble, specs, machines, population }
  where
  traverseSpecs = foldl (\acc t -> acc >>= \xs -> map (\s -> xs <> [ s ]) (parseSpec t)) (Right [])

-- | Run a population with its dry host: seat, settle, then each scripted
-- | event, settling after each.
runPopulation :: Boiler -> Population -> Either String Joint
runPopulation b population =
  let
    groundOf performed = groundAt population performed
    perform performed (line :: Line) = Tuple (performed <> [ Tuple line.instance line.command ]) (lookup line.command population.host.answers)
    seats = foldl (\acc i -> case i.seat of
      Just s -> acc <> [ Tuple i.id s ]
      Nothing -> acc) [] population.instances
    start = seat b.ensemble b.machines (groundOf []) seats
    go acc next = case acc of
      Left e -> Left e
      Right { joint, host } -> case settle b.ensemble b.machines groundOf perform 1000 host (next joint) of
        Left _ -> Left "did not come to rest"
        Right r -> Right r
  in
    map _.joint (foldl go (Right { joint: start, host: [] }) ([ identity ] <> map (\s -> injectWith s.instance s.event s.set) population.script))

-- | The same population with the script cut after `n` events.
upTo :: Int -> Population -> Population
upTo n p = p { script = takeN n p.script }
  where
  takeN k xs = foldl (\acc x -> if length acc < k then acc <> [ x ] else acc) [] xs

ensembleUnits :: Effect (Array Boolean)
ensembleUnits = do
  section "Ensemble — machines that talk"
  loaded <- loadBoiler
  case loaded of
    Left err -> do
      log ("  FATAL could not load the boiler: " <> err)
      a <- check "the boiler loads from its files" false
      pure [ a ]
    Right b -> do
      a <- check "the boiler loads from its files: one ensemble, three machines, zero lines of PureScript"
        (b.ensemble.id == "boiler" && length b.specs == 3)

      b1 <- check "and lints with nothing rejected"
        (null (rejections (lintEnsemble b.ensemble b.specs)))
      b2 <- check "the route cycle burner -> circuits -> burner is reported, not refused"
        (any (\f -> f.lint == "cycles") (warnings (lintEnsemble b.ensemble b.specs)))
      b3 <- check "its ground is one the file can run"
        (null (checkGround b.ensemble (groundAt b.population [])))

      -- Text and JSON, both ways.
      c <- check "the text form round-trips: parse (print e) is e"
        (parseText (printText b.ensemble) == Right b.ensemble)
      d <- check "the JSON form round-trips: decode (encode e) is e"
        (decodeEnsemble (encodeEnsemble b.ensemble) == Right b.ensemble)
      e <- check "printing what was parsed from printed text gives the same text"
        (map printText (parseText (printText b.ensemble)) == Right (printText b.ensemble))

      -- The sharing the README said could not be written.
      let
        after n = runPopulation b (upTo n b.population)
        burnerIn n = after n >>= \j -> case stateOf j (InstanceId "boiler") of
          Just s -> Right s
          Nothing -> Left "no burner"
      f <- check "a circuit calling for heat lights the burner"
        (burnerIn 1 == Right (StateId "firing"))
      g <- check "the heating satisfied while the cylinder reheats: the burner stays lit"
        (burnerIn 3 == Right (StateId "firing"))
      h <- check "and both satisfied: it goes out"
        (burnerIn 4 == Right (StateId "cold"))
      i <- check "a flame failure locks it out and faults both circuits"
        ( case after 6 of
            Right j ->
              stateOf j (InstanceId "boiler") == Just (StateId "locked-out")
                && stateOf j (InstanceId "radiators") == Just (StateId "fault")
                && stateOf j (InstanceId "cylinder") == Just (StateId "fault")
            Left _ -> false
        )

      -- The exact trace: the extinguish after the cylinder's release read
      -- both circuits, and cites the moves that took each out of wanting heat.
      j <- check "the extinguish's line names the derived facts its guard read, and the instances behind them"
        ( case after 4 of
            Right joint -> case find (\l -> l.command == CommandId "extinguish" && l.cause /= Seated) joint.trace of
              Just line ->
                map _.fact line.reads == map wrap [ "heating-wants", "water-wants" ]
                  && all (\r -> not r.value) line.reads
                  && any (\r -> any (\x -> x.instance == InstanceId "radiators" && x.cause == Injected) r.from) line.reads
                  && map _.over line.reads == [ [ InstanceId "radiators" ], [ InstanceId "cylinder" ] ]
              Nothing -> false
            Left _ -> false
        )

      -- The ordering rule: the host's listing order decides nothing.
      let
        shuffled = b.population { instances = reverse b.population.instances, pairs = reverse b.population.pairs }
      k <- check "instances and pairs supplied in reverse give the same trace and the same states"
        ( case runPopulation b b.population, runPopulation b shuffled of
            Right x, Right y -> x.trace == y.trace && x.history == y.history
            _, _ -> false
        )

      -- Pin the alphabet.
      l <- check "a host declaring every role it supplies agrees with the file"
        (agrees (reportRoles (Proxy :: Proxy (burner :: Unit, heating :: Unit, "hot-water" :: Unit)) b.ensemble))
      m <- check "and one missing a role does not"
        (not (agrees (reportRoles (Proxy :: Proxy (burner :: Unit, heating :: Unit)) b.ensemble)))

      -- The lints, one hole at a time.
      let
        holed = b.ensemble
          { routes = b.ensemble.routes <> [ { role: RoleId "heating", command: CommandId "no-such", answered: Nothing, event: EventId "demand", path: { direction: Along, relation: RelationId "fired-by" }, whose: Nothing, set: [] } ] }
      n <- check "a route naming a command its machine does not declare is rejected"
        (any (\fd -> fd.lint == "routes" && contains (Pattern "names a command its machine does not declare") fd.message) (rejections (lintEnsemble holed b.specs)))
      let
        wrongEvent = b.ensemble
          { routes = map (\r -> if r.event == EventId "demand" then r { event = EventId "mode" } else r) b.ensemble.routes }
      o <- check "a routed event the receiver does not declare is rejected, naming the receiver"
        (any (\fd -> contains (Pattern "which the receiving machine \"burner\" does not declare") fd.message) (rejections (lintEnsemble wrongEvent b.specs)))
      let
        badDerived = b.ensemble { derived = map (\dv -> dv { fact = wrap "no-such-fact" }) b.ensemble.derived }
      p <- check "a derived fact the machine does not declare as a truth is rejected"
        (any (\fd -> fd.lint == "derived" && contains (Pattern "is not a truth fact its machine declares") fd.message) (rejections (lintEnsemble badDerived b.specs)))

      -- Holding. A demand arriving while the burner is locked out is refused.
      -- Listed under `holding`, it is held, and delivered again when the
      -- burner comes to rest after its reset: the radiators, heating since,
      -- get their burner. Not listed, the demand is gone.
      let
        lockedThenCalled = b.population
          { script =
              [ { instance: InstanceId "radiators", event: EventId "calls", set: [] }
              , { instance: InstanceId "boiler", event: EventId "flame-failure", set: [] }
              , { instance: InstanceId "radiators", event: EventId "reset", set: [] }
              , { instance: InstanceId "radiators", event: EventId "mode", set: [] }
              , { instance: InstanceId "boiler", event: EventId "reset", set: [] }
              ]
          }
        holding = b { ensemble = b.ensemble { holding = [ { role: RoleId "burner", refusal: RefusalId "locked-out" } ] } }
        finalBurner which = runPopulation which lockedThenCalled >>= \joint -> case stateOf joint (InstanceId "boiler") of
          Just st -> Right st
          Nothing -> Left "no burner"
      q <- check "a refusal the file holds on is held, and delivered again when the receiver comes to rest"
        (finalBurner holding == Right (StateId "firing"))
      r <- check "and one it does not hold on is dropped"
        (finalBurner b == Right (StateId "cold"))

      -- Lowering: one module per machine (their existing lowerings) and one
      -- for the ensemble, with the property TLC checks.
      t <- check "the boiler and its population lower to TLA+: three machine modules and the ensemble's"
        ( case lowerEnsembleTla { source: "boiler.ensemble" } b.ensemble b.specs b.population of
            Right modules ->
              map _.name modules == [ "BurnerMachine", "HeatingMachine", "HotWaterMachine", "BoilerEnsemble" ]
                && any (\md -> contains (Pattern "ComesToRest == <>Rest") md.text) modules
                && any (\md -> contains (Pattern "M_Heating!Step(state[i], d.event, ConfigOf(i), Facts(i, d))") md.text) modules
            Left _ -> false
        )

      pure [ a, b1, b2, b3, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, t ]
  where
  wrap = FactId
