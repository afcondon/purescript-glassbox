-- | Test.Unit.EnsembleRound2
-- |
-- | The portfolio's second round of requirements (`glassbox-composition.md`,
-- | "Second round"), each from its smallest example: a route that follows only
-- | the pairs where a pair fact holds; an injected event that carries delivery
-- | facts; a run that repeats, stopped and named; a derived fact that wakes
-- | its instance when it changes.
module Test.Unit.EnsembleRound2
  ( round2Units
  ) where

import Prelude

import Data.Array (any, filter, find, length, null)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..), Replacement(..), contains, replaceAll)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Glassbox.Codec.JSON (parseSpec)
import Glassbox.Ensemble (Ensemble, Ground, InstanceId(..), Machines, PairFactId(..), RelationId(..), RoleId(..), ensembleVersionFor, machinesFor)
import Glassbox.Ensemble.Codec (decodeEnsemble, encodeEnsemble, parsePopulation, printEnsemble)
import Glassbox.Ensemble.Lint (checkInjection, checkScript, lintEnsemble)
import Glassbox.Ensemble.Lower.TLA (lowerEnsembleTla)
import Glassbox.Ensemble.Run (Cause(..), Ending(..), Line, injectWith, seat, settle, settleWatching, stateOf)
import Glassbox.Ensemble.Text (parseText, printText)
import Glassbox.Lint (rejections)
import Glassbox.Spec (CommandId(..), EventId(..), FactId(..), Spec, StateId(..))
import Test.Harness (check, section)

-- =============================================================================
-- Fixtures
-- =============================================================================

checkoutJson :: String
checkoutJson = """
{ "glassbox": 2, "id": "checkout", "initial": "in-step",
  "states": [ { "id": "in-step" }, { "id": "ahead", "entry": ["push"] } ],
  "events": [ { "id": "pushed", "source": "runtime" } ],
  "commands": [ { "id": "push" } ],
  "rules": [
    { "from": "in-step", "on": "pushed", "cases": [ { "stay": true } ] },
    { "from": "ahead", "on": "pushed", "cases": [ { "to": "in-step" } ] } ] }
"""

pkgJson :: String
pkgJson = """
{ "glassbox": 3, "id": "pkg", "initial": "released",
  "states": [ { "id": "released" }, { "id": "unreleased", "entry": ["build"] } ],
  "events": [ { "id": "source-changed", "source": "runtime" }, { "id": "built", "source": "runtime" } ],
  "facts": [ { "id": "change-touches-it", "kind": "truth" } ],
  "commands": [ { "id": "build" } ],
  "rules": [
    { "from": "released", "on": "source-changed", "cases": [ { "when": { "fact": "change-touches-it" }, "to": "unreleased" }, { "stay": true } ] },
    { "from": "released", "on": "built", "cases": [ { "stay": true } ] },
    { "from": "unreleased", "on": "source-changed", "cases": [ { "stay": true } ] },
    { "from": "unreleased", "on": "built", "cases": [ { "to": "released" } ] } ] }
"""

-- | One checkout holding `a` and `b`; its work touches only `b`.
touchText :: String
touchText = """ensemble  touch  "A checkout of a repository holding two packages"
format    2

roles
  pkg  pkg  "A package"
  checkout  checkout  "A checkout"

relations
  copy-of  checkout -> pkg  "A package this checkout holds"
    pair  touches  "This checkout's work touches the package"

routes
  checkout push  answered pushed  ->  source-changed  along copy-of  where touches
    set  change-touches-it  from  touches
"""

touchPopulation :: String
touchPopulation = """
{ "instances": [
    { "id": "a", "role": "pkg", "seat": "released" },
    { "id": "b", "role": "pkg", "seat": "released" },
    { "id": "mbp", "role": "checkout", "seat": "ahead" } ],
  "pairs": [
    { "relation": "copy-of", "from": "mbp", "to": "a", "facts": { "touches": false } },
    { "relation": "copy-of", "from": "mbp", "to": "b", "facts": { "touches": true } } ],
  "answers": { "push": "pushed", "build": "built" },
  "script": [ { "instance": "a", "event": "source-changed", "set": { "change-touches-it": true } } ] }
"""

-- | c takes a and b. b announces while a is still on its way; c waits on
-- | `in-flight`; then a's publish fails.
partJson :: String
partJson = """
{ "glassbox": 3, "id": "part", "initial": "done",
  "states": [
    { "id": "working", "entry": ["work"] }, { "id": "checking", "entry": ["check"] },
    { "id": "publishing", "entry": ["publish"] }, { "id": "announcing", "entry": ["announce"] },
    { "id": "done" }, { "id": "waiting" }, { "id": "rebuilding", "entry": ["build"] } ],
  "events": [
    { "id": "worked", "source": "runtime" }, { "id": "checked", "source": "runtime" },
    { "id": "published", "source": "runtime" }, { "id": "failed", "source": "runtime" },
    { "id": "announced", "source": "runtime" }, { "id": "changed", "source": "runtime" },
    { "id": "settled", "source": "runtime" }, { "id": "built", "source": "runtime" } ],
  "facts": [ { "id": "in-flight", "kind": "truth" } ],
  "commands": [ { "id": "work" }, { "id": "check" }, { "id": "publish" }, { "id": "announce" }, { "id": "build" } ],
  "rules": [
    { "from": "working", "on": "worked", "cases": [ { "to": "checking" } ] },
    { "from": "checking", "on": "checked", "cases": [ { "to": "publishing" } ] },
    { "from": "publishing", "on": "published", "cases": [ { "to": "announcing" } ] },
    { "from": "publishing", "on": "failed", "cases": [ { "stay": true } ] },
    { "from": "announcing", "on": "announced", "cases": [ { "to": "done" } ] },
    { "from": "done", "on": "changed", "cases": [ { "when": { "fact": "in-flight" }, "to": "waiting" }, { "to": "rebuilding" } ] },
    { "from": "waiting", "on": "changed", "cases": [ { "when": { "fact": "in-flight" }, "stay": true }, { "to": "rebuilding" } ] },
    { "from": "waiting", "on": "settled", "cases": [ { "when": { "fact": "in-flight" }, "stay": true }, { "to": "rebuilding" } ] },
    { "from": "rebuilding", "on": "built", "cases": [ { "to": "done" } ] } ] }
"""

wakeText :: String
wakeText = """ensemble  wake  "c waits on a and b; a fails"
format    2

roles
  part  part  "A package"

relations
  upstream-of  part -> part  "Takes the other by path"
    pair  can-change  "The other can still change"

routes
  part announce  ->  changed  against upstream-of

derived
  part  in-flight  some  along upstream-of  where can-change  in working, checking, publishing, announcing  wakes settled when false
"""

-- | Two balls hit back and forth for ever.
ballJson :: String
ballJson = """
{ "glassbox": 2, "id": "ball", "initial": "idle",
  "states": [ { "id": "idle" }, { "id": "hit", "entry": ["swing"] } ],
  "events": [ { "id": "served", "source": "runtime" }, { "id": "swung", "source": "runtime" } ],
  "commands": [ { "id": "swing" } ],
  "rules": [
    { "from": "idle", "on": "served", "cases": [ { "to": "hit" } ] },
    { "from": "idle", "on": "swung", "cases": [ { "stay": true } ] },
    { "from": "hit", "on": "served", "cases": [ { "stay": true } ] },
    { "from": "hit", "on": "swung", "cases": [ { "to": "idle" } ] } ] }
"""

rallyText :: String
rallyText = """ensemble  rally  "Two balls, for ever"
format    1

roles
  ball  ball  "A ball"

relations
  partner  ball -> ball  "The other one"

routes
  ball swing  answered swung  ->  served  along partner
"""

-- =============================================================================

loaded :: String -> Array String -> Either String { ensemble :: Ensemble, specs :: Array Spec, machines :: Machines }
loaded text machineTexts = do
  ensemble <- parseText text
  specs <- traverse parseSpec machineTexts
  machines <- case machinesFor ensemble specs of
    Left problems -> Left (show problems)
    Right m -> Right m
  pure { ensemble, specs, machines }

answersOf :: Array (Tuple String String) -> Line -> Maybe EventId
answersOf table line = map EventId (lookup' line.command)
  where
  lookup' (CommandId c) = map (\(Tuple _ e) -> e) (find (\(Tuple k _) -> k == c) table)

round2Units :: Effect (Array Boolean)
round2Units = do
  section "Ensemble, second round — where on a route, injected facts, cycles, wakes"
  case loaded touchText [ checkoutJson, pkgJson ], loaded wakeText [ partJson ], loaded rallyText [ ballJson ], parsePopulation touchPopulation of
    Right touch, Right wake, Right rally, Right population -> do
      -- 1. A route that follows only the pairs where a pair fact holds.
      let
        ground = { instances: map (\i -> { id: i.id, role: i.role, config: i.config, facts: i.facts }) population.instances
                 , pairs: map (\p -> { relation: p.relation, from: p.from, to: p.to, facts: map (\(Tuple k _) -> Tuple k (k == PairFactId "touches" && p.to == InstanceId "b")) p.facts }) population.pairs }
        seats = [ Tuple (InstanceId "a") (StateId "released"), Tuple (InstanceId "b") (StateId "released"), Tuple (InstanceId "mbp") (StateId "ahead") ]
        perform h line = Tuple h (answersOf [ Tuple "push" "pushed", Tuple "build" "built" ] line)
        pushed = settle touch.ensemble touch.machines (const ground) perform 100 unit (seat touch.ensemble touch.machines ground seats)
      a <- check "1. a push reaches only the package its work touches: b builds, a hears nothing"
        ( case pushed of
            Right { joint } ->
              map (\l -> Tuple l.instance l.command) joint.trace == [ Tuple (InstanceId "mbp") (CommandId "push"), Tuple (InstanceId "b") (CommandId "build") ]
                && not (any (\n -> n.instance == InstanceId "a") joint.notes)
            Left _ -> false
        )
      b <- check "1. the text form says `where touches`, is format 2, and round-trips through text and JSON"
        ( contains (Pattern "along copy-of  where touches") (printText touch.ensemble)
            && ensembleVersionFor touch.ensemble == 2
            && parseText (printText touch.ensemble) == Right touch.ensemble
            && decodeEnsemble (encodeEnsemble touch.ensemble) == Right touch.ensemble
            && contains (Pattern "\"where\":\"touches\"") (printEnsemble touch.ensemble)
        )
      c <- check "1. a route filtering on a pair fact its relation does not declare is rejected"
        ( let holed = touch.ensemble { routes = map (_ { whose = Just (PairFactId "no-such") }) touch.ensemble.routes }
          in any (\f -> contains (Pattern "follows only the pairs where `no-such` holds") f.message) (rejections (lintEnsemble holed touch.specs))
        )
      d <- check "1. a version 2 ensemble written as version 1 is read as the 2 it is"
        (map _.version (parseText (replaceFormat touchText)) == Right 2)
      e <- check "1. the lowering follows only those pairs: each receiver is guarded on the pair fact"
        ( case lowerEnsembleTla { source: "touch" } touch.ensemble touch.specs population of
            Right ms -> any (\m -> contains (Pattern "(IF PairFactAt(performed \\cup {<<\"mbp\", c>>}, \"copy-of\", \"mbp\", \"a\", \"touches\") THEN") m.text) ms
            Left _ -> false
        )

      -- 2. An injected event carrying delivery facts.
      let
        injected facts = settle touch.ensemble touch.machines (const ground) perform 100 unit
          (injectWith (InstanceId "a") (EventId "source-changed") facts (seat touch.ensemble touch.machines ground seats))
        aIn r = case r of
          Right { joint } -> stateOf joint (InstanceId "a")
          Left _ -> Nothing
        aBuilt r = case r of
          Right { joint } -> any (\l -> l.instance == InstanceId "a" && l.command == CommandId "build" && l.cause == Injected) joint.trace
          Left _ -> false
      f <- check "2. source-changed injected with change-touches-it true makes a build"
        (aBuilt (injected [ Tuple (FactId "change-touches-it") true ]) && aIn (injected [ Tuple (FactId "change-touches-it") true ]) == Just (StateId "released"))
      g <- check "2. and without it, a stays, as a delivery fact is false outside a delivery that sets it"
        (not (aBuilt (injected [])))
      h <- check "2. the population's script carries it, and checkScript accepts it"
        (population.script == [ { instance: InstanceId "a", event: EventId "source-changed", set: [ Tuple (FactId "change-touches-it") true ] } ] && null (checkScript touch.ensemble population))
      i <- check "2. setting a fact no route sets is refused: it is a host fact, not a delivery fact"
        (any (contains (Pattern "is not a delivery fact")) (checkInjection touch.ensemble (RoleId "pkg") [ FactId "something-else" ]))
      j <- check "2. the lowering carries the facts with the scripted event"
        ( case lowerEnsembleTla { source: "touch" } touch.ensemble touch.specs population of
            Right ms -> any (\m -> contains (Pattern "set |-> (\"change-touches-it\" :> TRUE)") m.text) ms
            Left _ -> false
        )

      -- 3. A run that will never come to rest, told apart from a long one.
      let
        rallyGround = { instances: [ ball "left", ball "right" ], pairs: [ partner "left" "right", partner "right" "left" ] }
        ball n = { id: InstanceId n, role: RoleId "ball", config: [], facts: [] }
        partner x y = { relation: RelationId "partner", from: InstanceId x, to: InstanceId y, facts: [] }
        swing hostValue line = Tuple hostValue (answersOf [ Tuple "swing" "swung" ] line)
        rallied = settleWatching rally.ensemble rally.machines (const rallyGround) swing 100000 unit
          (seat rally.ensemble rally.machines rallyGround [ Tuple (InstanceId "left") (StateId "hit") ])
      k <- check "3. a looping ensemble is reported as a cycle within a few commands, naming instances and commands"
        ( case rallied of
            Cycled { joint } cycle ->
              length joint.trace < 10
                && cycle.instances == [ InstanceId "left", InstanceId "right" ]
                && cycle.commands == [ CommandId "swing" ]
            _ -> false
        )
      l <- check "3. and a run that comes to rest is not mistaken for one"
        ( case settleWatching touch.ensemble touch.machines (const ground) perform 100 unit (seat touch.ensemble touch.machines ground seats) of
            Rested _ -> true
            _ -> false
        )

      -- 4. A derived fact that wakes its instance.
      let
        wakeGround :: Set InstanceId -> Ground
        wakeGround stuck =
          { instances: map (\n -> { id: InstanceId n, role: RoleId "part", config: [], facts: [] }) [ "a", "b", "c" ]
          , pairs: map (\u -> { relation: RelationId "upstream-of", from: InstanceId "c", to: InstanceId u, facts: [ Tuple (PairFactId "can-change") (not (Set.member (InstanceId u) stuck)) ] }) [ "a", "b" ]
          }
        failing stuck line =
          if line.instance == InstanceId "a" && line.command == CommandId "publish" then Tuple (Set.insert (InstanceId "a") stuck) (Just (EventId "failed"))
          else Tuple stuck (answersOf [ Tuple "work" "worked", Tuple "check" "checked", Tuple "publish" "published", Tuple "announce" "announced", Tuple "build" "built" ] line)
        wakeSeats = [ Tuple (InstanceId "a") (StateId "working"), Tuple (InstanceId "b") (StateId "publishing"), Tuple (InstanceId "c") (StateId "done") ]
        runWith ens = settle ens wake.machines wakeGround failing 100 Set.empty (seat ens wake.machines (wakeGround Set.empty) wakeSeats)
        cIn r = case r of
          Right { joint } -> stateOf joint (InstanceId "c")
          Left _ -> Nothing
        asleep = wake.ensemble { derived = map (_ { wake = Nothing }) wake.ensemble.derived }
      m <- check "4. without a wake, c waits for ever once a's publish fails"
        (cIn (runWith asleep) == Just (StateId "waiting"))
      n <- check "4. with `wakes settled when false`, c is woken and builds once"
        ( case runWith wake.ensemble of
            Right { joint } ->
              stateOf joint (InstanceId "c") == Just (StateId "done")
                && length (filter (\ln -> ln.instance == InstanceId "c" && ln.command == CommandId "build") joint.trace) == 1
            Left _ -> false
        )
      o <- check "4. and the build's line names the failed publish as its cause, and the wake as its event"
        ( case runWith wake.ensemble of
            Right { joint } -> case find (\ln -> ln.command == CommandId "build") joint.trace, find (\ln -> ln.command == CommandId "publish" && ln.instance == InstanceId "a") joint.trace of
              Just build, Just publish ->
                build.cause == After publish.number && map _.event build.via == Just (EventId "settled")
              _, _ -> false
            Left _ -> false
        )
      p <- check "4. the text form says `wakes settled when false`, is format 2, and round-trips"
        ( contains (Pattern "wakes settled when false") (printText wake.ensemble)
            && ensembleVersionFor wake.ensemble == 2
            && parseText (printText wake.ensemble) == Right wake.ensemble
            && decodeEnsemble (encodeEnsemble wake.ensemble) == Right wake.ensemble
        )
      q <- check "4. a wake naming an event the machine does not declare is rejected"
        ( let holed = wake.ensemble { derived = map (_ { wake = Just { event: EventId "no-such", when: Nothing } }) wake.ensemble.derived }
          in any (\finding -> contains (Pattern "wakes its instance with `no-such`, which its machine does not declare") finding.message) (rejections (lintEnsemble holed wake.specs))
        )
      r <- check "4. the lowering keeps what each instance last saw, and queues the wake on a change"
        ( case parsePopulation wakePopulation of
            Right pop -> case lowerEnsembleTla { source: "wake" } wake.ensemble wake.specs pop of
              Right ms -> any (\md -> contains (Pattern "NewSeen(st, done) ==") md.text && contains (Pattern "# seen[<<\"c\", \"in-flight\">>] /\\ DerivedIn(st, done, \"c\", \"in-flight\") = FALSE THEN") md.text) ms
              Left _ -> false
            Left _ -> false
        )
      -- Wakes are evaluated only where a change could have been seen: at the
      -- instances whose path reaches the one that moved, or everywhere when the
      -- host hands over a changed ground. Counted, not timed. A comb of 20
      -- independent pairs (a_k working, c_k waiting on it): the full sweep
      -- evaluated all 40 instances after every one of ~100 steps.
      let
        combGround :: Ground
        combGround =
          { instances: Array.concatMap (\k -> [ part ("a" <> show k), part ("c" <> show k) ]) (Array.range 10 29)
          , pairs: map (\k -> { relation: RelationId "upstream-of", from: InstanceId ("c" <> show k), to: InstanceId ("a" <> show k), facts: [ Tuple (PairFactId "can-change") true ] }) (Array.range 10 29)
          }
        part n = { id: InstanceId n, role: RoleId "part", config: [], facts: [] }
        combSeats = Array.concatMap (\k -> [ Tuple (InstanceId ("a" <> show k)) (StateId "working"), Tuple (InstanceId ("c" <> show k)) (StateId "done") ]) (Array.range 10 29)
        combed = settle wake.ensemble wake.machines (const combGround) (\hv line -> failing hv line) 1000 Set.empty
          (seat wake.ensemble wake.machines combGround combSeats)
      t <- check "4. wakes are evaluated only near the instance that moved: a comb of 20 pairs costs under 7 evaluations a pair, not 40 a step"
        ( case combed of
            Right { joint } -> joint.wakeEvaluations <= 7 * 20 && length joint.trace >= 4 * 20
            Left _ -> false
        )
      pure [ a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, t ]
    _, _, _, _ -> do
      log "  FATAL a round-two fixture does not load"
      x <- check "the round-two fixtures load" false
      pure [ x ]
  where
  replaceFormat = replaceAll (Pattern "format    2") (Replacement "format    1")

wakePopulation :: String
wakePopulation = """
{ "instances": [ { "id": "a", "role": "part", "seat": "working" }, { "id": "b", "role": "part", "seat": "publishing" }, { "id": "c", "role": "part", "seat": "done" } ],
  "pairs": [ { "relation": "upstream-of", "from": "c", "to": "a", "facts": { "can-change": true } },
             { "relation": "upstream-of", "from": "c", "to": "b", "facts": { "can-change": true } } ],
  "answers": { "work": "worked", "check": "checked", "publish": "published", "announce": "announced", "build": "built" } }
"""

