-- | Glassbox.Ensemble.Run
-- |
-- | Running an ensemble: a **pure step over the joint state**, as
-- | `Glassbox.Run.step` is for one machine. Each instance is stepped by
-- | `Glassbox.Run.step` itself, unmodified, on a world this module builds:
-- | the host's config and facts, the derived facts computed over the joint
-- | state, and the facts of the delivery being made.
-- |
-- | ### The joint state
-- |
-- | Each instance's state, kept as the list of states it has been in with
-- | the cause that moved it into each; one FIFO queue of work; the events held
-- | per instance; how many commands each instance has outstanding; and the
-- | trace. The queue holds **commands** to perform and **deliveries** (an
-- | event for an instance, with its cause and, if routed, its sender).
-- |
-- | ### The loop a host runs
-- |
-- | `seat` once; then `advance` until it says `AtRest`. Each time it says
-- | `Owes`, the host performs that command, updates its ground if it likes,
-- | and hands the answer to `answer`. `settle` is that loop for a host that
-- | is itself a pure function, which is what the tests and the CLI use.
-- |
-- | ### The ordering rule
-- |
-- | Nothing depends on the order in which the host lists instances or pairs:
-- | seating is in role order, then by instance id; one FIFO queue; a performed
-- | command queues its answer, then its routes in file order, each route's
-- | receivers by instance id; held events go back on the end of the queue in
-- | the order they were held; the ground is read when a delivery is stepped.
-- |
-- | ### The trace, exactly
-- |
-- | Each command's line names the delivery that caused it and, for every
-- | derived fact the guard read, the instances that value depended on and the
-- | cause that brought each into the membership that mattered. "Brought into"
-- | is meant exactly: a copy that has been `in-step` or `behind` since its own
-- | push is cited by that push, not by a later fast-forward that moved it
-- | from one state in the set to another, because the later move changed
-- | nothing the fact could see.
-- |
-- | ### Wakes (format 2)
-- |
-- | A derived fact may name an event that **wakes** its instance when the
-- | fact's value changes. After every step (a delivery stepped, or an answer
-- | taken), each derived fact that names a wake is evaluated at every instance
-- | of its role, and where its value differs from the one that instance last
-- | saw (in the direction named, if one is), the wake event is queued for that
-- | instance, after the step's own work, instances by id and facts in file
-- | order. The wake's cause is the step's cause, so the trace still says why.
-- |
-- | ### Cost
-- |
-- | The ground is indexed once per `advance` and per `answer` (instances by
-- | id, pairs by relation and end), so a delivery costs the degree of the
-- | instances it touches, not the size of the ground. `settleWatching` also
-- | stops a run whose joint state repeats, and says which lines repeat.
module Glassbox.Ensemble.Run
  ( Cause(..)
  , Sender
  , Delivery
  , Reading
  , Line
  , Note
  , Item(..)
  , Entry
  , Joint
  , Progress(..)
  , seat
  , inject
  , injectWith
  , advance
  , answer
  , settle
  , Settled
  , Ending(..)
  , Cycle
  , settleWatching
  , stateOf
  , statesOf
  , worldOf
  , causeText
  ) where

import Prelude

import Data.Array (catMaybes, concatMap, elem, filter, find, foldl, index, length, nub, null, reverse, snoc, sort, sortBy, takeWhile, uncons)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldMap)
import Data.Int.Bits (xor)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..))
import Glassbox.Ensemble
  ( Derived
  , Direction(..)
  , Ensemble
  , Ground
  , Instance
  , InstanceId(..)
  , Machines
  , Pair
  , PairFactId
  , Path
  , Quantifier(..)
  , Route
  , deliveryFacts
  , derivedFor
  , holdsOn
  )
import Glassbox.Run (World, evalGuard, setConfig, setFact, step, worldFrom)
import Glassbox.Spec (CommandId(..), EventId(..), Expr(..), FactId(..), Guard(..), Outcome(..), StateId(..), Value(..), entryOf, ruleFor)

-- | Why something happened: the instance was seated, a numbered command of
-- | the trace led to it, or the host put an event in from outside.
data Cause = Seated | After Int | Injected

derive instance eqCause :: Eq Cause
derive instance ordCause :: Ord Cause

causeText :: Cause -> String
causeText = case _ of
  Seated -> "seated"
  After n -> "#" <> show n
  Injected -> "injected"

-- | Who sent a routed event, and by which route (its index in the file).
type Sender =
  { instance :: InstanceId
  , route :: Int
  }

-- | An event for an instance. `facts` are delivery facts set from outside,
-- | for an injected event (`injectWith`); a routed event's come from its
-- | route and pair.
type Delivery =
  { instance :: InstanceId
  , event :: EventId
  , cause :: Cause
  , sender :: Maybe Sender
  , facts :: Array (Tuple FactId Boolean)
  }

-- | One derived fact a guard read: its value; `over`, every instance it
-- | ranged over (after any `where`), which is what a host resolving a command
-- | such as `move-pin` needs; and `from`, the instances whose **states** the
-- | value depended on, each with the cause that brought it into the
-- | membership that mattered. A fact with no `in` reads no state, so its
-- | `from` is empty.
type Reading =
  { fact :: FactId
  , value :: Boolean
  , over :: Array InstanceId
  , from :: Array { instance :: InstanceId, cause :: Cause }
  }

-- | One command, numbered from 1. `via` is the delivery that caused it
-- | (absent for seating), `reads` what its guard read.
type Line =
  { number :: Int
  , instance :: InstanceId
  , command :: CommandId
  , cause :: Cause
  , via :: Maybe { event :: EventId, sender :: Maybe InstanceId }
  , reads :: Array Reading
  }

-- | One delivery stepped: what arrived, from where, what the machine did.
type Note =
  { instance :: InstanceId
  , event :: EventId
  , sender :: Maybe InstanceId
  , cause :: Cause
  , from :: StateId
  , outcome :: Outcome
  , held :: Boolean
  }

data Item
  = Perform Int
  | Deliver Delivery

type Entry =
  { state :: StateId
  , cause :: Cause
  }

-- | `current` and `stateHash` restate the last entry of each history, kept
-- | so that a state can be read, and a joint state compared, without walking
-- | a history. `seen` is the value of each waking derived fact each instance
-- | last saw.
type Joint =
  { history :: Map InstanceId (Array Entry)
  , queue :: Array Item
  , held :: Map InstanceId (Array Delivery)
  , outstanding :: Map InstanceId Int
  , trace :: Array Line
  , notes :: Array Note
  , current :: Map InstanceId StateId
  , stateHash :: Int
  , seen :: Map (Tuple InstanceId FactId) Boolean
  , wakeGround :: Array Pair
  , groundDirty :: Boolean
  , wakeEvaluations :: Int
  }

-- | Where `advance` stopped: everything at rest, or a command the host owes.
data Progress
  = AtRest Joint
  | Owes Line Joint

-- =============================================================================
-- The ground, indexed
-- =============================================================================

-- | The ground as the runtime reads it. Measured on 2026-12-02 (see
-- | `glassbox-composition.md`, "Second round"): indexing it into maps at every
-- | `advance` and `answer` cost far more than the scans it saved, because a
-- | host hands over a new ground at every step, so the ground is scanned.
type Index = { ground :: Ground }

indexGround :: Ground -> Index
indexGround ground = { ground }

lookupInstance :: Index -> InstanceId -> Maybe Instance
lookupInstance ix i = find (\inst -> inst.id == i) ix.ground.instances

-- | The pairs a path follows from one instance, each with the instance it
-- | reaches, by that instance's id.
reachedPairs :: Index -> Path -> InstanceId -> Array (Tuple InstanceId Pair)
reachedPairs ix path from = sortBy (comparing (\(Tuple i _) -> i)) case path.direction of
  Along -> map (\p -> Tuple p.to p) (filter (\p -> p.from == from && p.relation == path.relation) ix.ground.pairs)
  Against -> map (\p -> Tuple p.from p) (filter (\p -> p.to == from && p.relation == path.relation) ix.ground.pairs)

-- | The instances a path reaches, keeping only the pairs whose pair fact
-- | holds when one is named.
reachedWhere :: Index -> Path -> Maybe PairFactId -> InstanceId -> Array InstanceId
reachedWhere ix path whose from = nub (map (\(Tuple i _) -> i) (filter (holdsFor whose) (reachedPairs ix path from)))

holdsFor :: Maybe PairFactId -> Tuple InstanceId Pair -> Boolean
holdsFor whose (Tuple _ p) = case whose of
  Nothing -> true
  Just pf -> pairFact pf p

pairFact :: PairFactId -> Pair -> Boolean
pairFact pf p = maybe false (\(Tuple _ v) -> v) (find (\(Tuple k _) -> k == pf) p.facts)

-- =============================================================================
-- Seating
-- =============================================================================

-- | Put every instance of the ground in its state (the seat given, or its
-- | machine's initial state) and owe its entry commands. Instances are taken
-- | in role order, then by id.
seat :: Ensemble -> Machines -> Ground -> Array (Tuple InstanceId StateId) -> Joint
seat ensemble machines ground seats = noteWakes ensemble ix (foldl seatOne empty (ordered ensemble ground.instances))
  where
  ix = indexGround ground
  empty =
    { history: Map.empty
    , queue: []
    , held: Map.empty
    , outstanding: Map.empty
    , trace: []
    , notes: []
    , current: Map.empty
    , stateHash: 0
    , seen: Map.empty
    , wakeGround: wakeProjection ensemble ground
    , groundDirty: false
    , wakeEvaluations: 0
    }
  seats' = Map.fromFoldable seats
  seatOne joint inst = case Map.lookup inst.role machines of
    Nothing -> joint
    Just spec ->
      let
        state = fromMaybe spec.initial (Map.lookup inst.id seats')
        joint' = joint
          { history = Map.insert inst.id [ { state, cause: Seated } ] joint.history
          , current = Map.insert inst.id state joint.current
          , stateHash = joint.stateHash `xor` stateKey inst.id state
          }
      in
        owe inst.id Seated Nothing [] (entryOf spec state) joint'

-- | Instances in role order, then by id.
ordered :: Ensemble -> Array Instance -> Array Instance
ordered ensemble = sortBy (comparing key)
  where
  key inst = Tuple (fromMaybe (length ensemble.roles) (Array.findIndex (\r -> r.id == inst.role) ensemble.roles)) inst.id

-- | Put an event on the end of the queue from outside: a person pressed
-- | something, a sensor reported.
inject :: InstanceId -> EventId -> Joint -> Joint
inject who event = injectWith who event []

-- | The same, with delivery facts set for this one delivery, as a route
-- | would set them (`set change-touches-it from touches`). The facts should be
-- | delivery facts of the receiver's role; `Glassbox.Ensemble.Lint.checkInjection`
-- | says when they are not.
injectWith :: InstanceId -> EventId -> Array (Tuple FactId Boolean) -> Joint -> Joint
injectWith who event facts joint =
  joint { queue = snoc joint.queue (Deliver { instance: who, event, cause: Injected, sender: Nothing, facts }) }

-- | Number the commands, append them to the trace, and queue them.
owe :: InstanceId -> Cause -> Maybe { event :: EventId, sender :: Maybe InstanceId } -> Array Reading -> Array CommandId -> Joint -> Joint
owe who cause via reads commands joint = foldl one joint commands
  where
  one j command =
    let
      number = length j.trace + 1
      line = { number, instance: who, command, cause, via, reads }
    in
      j
        { trace = snoc j.trace line
        , queue = snoc j.queue (Perform number)
        , outstanding = Map.alter (Just <<< (_ + 1) <<< fromMaybe 0) who j.outstanding
        }

-- =============================================================================
-- Stepping
-- =============================================================================

-- | Step deliveries off the head of the queue until the head is a command the
-- | host must perform (`Owes`, with that command taken off the queue), or the
-- | queue is empty (`AtRest`).
advance :: Ensemble -> Machines -> Ground -> Joint -> Progress
advance ensemble machines ground = go
  where
  ix = indexGround ground
  go joint = step' (noteGround ensemble ground joint)
  step' joint = case uncons joint.queue of
    Nothing -> AtRest joint
    Just { head: Perform n, tail } -> case index joint.trace (n - 1) of
      Just line -> Owes line (joint { queue = tail })
      Nothing -> step' (joint { queue = tail })
    Just { head: Deliver d, tail } -> step' (deliver ensemble machines ix d (joint { queue = tail }))

deliver :: Ensemble -> Machines -> Index -> Delivery -> Joint -> Joint
deliver ensemble machines ix d joint = case lookupInstance ix d.instance, Map.lookup d.instance joint.current of
  Just inst, Just here -> case Map.lookup inst.role machines of
    Nothing -> joint
    Just spec ->
      let
        world = worldFor ensemble machines ix joint inst (Just d)
        Tuple next record = step spec world here d.event
        reads = readsOf ensemble machines ix joint inst world here d.event
        holding = case record.outcome of
          Refuse tag -> holdsOn ensemble inst.role tag
          _ -> false
        note =
          { instance: d.instance
          , event: d.event
          , sender: map _.instance d.sender
          , cause: d.cause
          , from: here
          , outcome: record.outcome
          , held: holding
          }
        noted = joint { notes = snoc joint.notes note }
        via = Just { event: d.event, sender: map _.instance d.sender }
      in
        case record.outcome of
          Refuse _
            | holding -> noted { held = Map.alter (Just <<< (_ `snoc` d) <<< fromMaybe []) d.instance noted.held }
            | otherwise -> noted
          Stay -> noted
          Move _ ->
            let
              moved = noted
                { history = Map.alter (Just <<< (_ `snoc` { state: next, cause: d.cause }) <<< fromMaybe []) d.instance noted.history
                , current = Map.insert d.instance next noted.current
                , stateHash = noted.stateHash `xor` stateKey d.instance here `xor` stateKey d.instance next
                }
              owed = owe d.instance d.cause via reads record.commands moved
            in
              wakeUp ensemble ix d.cause (Just d.instance) (comeToRest d.instance owed)
  _, _ -> joint

-- | The host's answer to command `n`: queue the answer to the instance that
-- | issued it, then every route on that command, in file order, to its
-- | receivers by id.
answer :: Ensemble -> Machines -> Ground -> Int -> Maybe EventId -> Joint -> Joint
answer ensemble _machines ground n reply joint = case index joint.trace (n - 1) of
  Nothing -> joint
  Just line -> case lookupInstance ix line.instance of
    Nothing -> joint
    Just inst ->
      let
        settled = joint { outstanding = Map.alter (map (\k -> max 0 (k - 1))) line.instance joint.outstanding }
        own = case reply of
          Just event -> [ Deliver { instance: line.instance, event, cause: After n, sender: Nothing, facts: [] } ]
          Nothing -> []
        routed = concatMap (routeOut inst line) (Array.mapWithIndex Tuple ensemble.routes)
        queued = settled { queue = settled.queue <> own <> routed }
        rested = case reply of
          Nothing -> comeToRest line.instance queued
          Just _ -> queued
      in
        wakeUp ensemble ix (After n) Nothing (noteGround ensemble ground rested)
  where
  ix = indexGround ground
  routeOut inst line (Tuple i route) =
    if route.role == inst.role && route.command == line.command && answeredBy route then
      map
        (\receiver -> Deliver { instance: receiver, event: route.event, cause: After n, sender: Just { instance: inst.id, route: i }, facts: [] })
        (sort (reachedWhere ix route.path route.whose inst.id))
    else []

  answeredBy :: Route -> Boolean
  answeredBy route = case route.answered of
    Nothing -> true
    Just event -> reply == Just event

-- | An instance with nothing outstanding has come to rest: what it held goes
-- | back on the end of the queue, in the order it was held.
comeToRest :: InstanceId -> Joint -> Joint
comeToRest who joint =
  if fromMaybe 0 (Map.lookup who joint.outstanding) == 0 then case Map.lookup who joint.held of
    Just held | not (null held) ->
      joint
        { queue = joint.queue <> map Deliver held
        , held = Map.delete who joint.held
        }
    _ -> joint
  else joint

-- | The wakes: every waking derived fact, at every instance of its role, by
-- | id; where its value changed (in the direction named), queue its event.
-- | Nothing at all for an ensemble with no wakes.
-- |
-- | **Only where a change could have been seen.** A derived fact at an
-- | instance reads the states of the instances its path reaches and the pairs
-- | of its relation. So after a step it can have changed only at an instance
-- | from which the path reaches the one that moved, or anywhere if the host
-- | handed over a ground whose pairs for the waking facts' relations differ
-- | (`noteGround`). Every other instance's value is the one it last saw, so
-- | evaluating it there could never queue a wake, and is skipped. The
-- | instances evaluated are taken in id order and the facts in file order,
-- | so the wakes queued are exactly those the full sweep queued, in the same
-- | order. Until 2026-12-02 (evening) it was the full sweep, every instance
-- | at every step: steps x instances x reach.
wakeUp :: Ensemble -> Index -> Cause -> Maybe InstanceId -> Joint -> Joint
wakeUp ensemble ix cause moved joint =
  if null waking then joint
  else if joint.groundDirty then foldl (visit (\_ _ -> true)) (joint { groundDirty = false }) (sortBy (comparing _.id) ix.ground.instances)
  else case moved of
    Nothing -> joint
    Just mover ->
      let
        -- For each waking fact, the instances from which its path reaches
        -- the mover: the path followed backwards from the mover.
        reaching = map (\d -> Tuple d.fact (reachedWhere ix (backwards d.path) Nothing mover)) waking
        near inst d = maybe false (\(Tuple _ is) -> inst.id `elem` is) (find (\(Tuple f _) -> f == d.fact) reaching)
        candidates = sort (nub (concatMap (\(Tuple _ is) -> is) reaching))
        instances = Array.mapMaybe (lookupInstance ix) candidates
      in
        foldl (visit near) joint instances
  where
  waking = filter (\d -> maybe false (const true) d.wake) ensemble.derived
  visit near j inst = foldl (check inst) j (filter (\d -> d.role == inst.role && near inst d) waking)
  check inst j d = case d.wake of
    Nothing -> j
    Just w ->
      let
        key = Tuple inst.id d.fact
        now = (evaluate ix j inst.id d).value
        before = Map.lookup key j.seen
        recorded = j { seen = Map.insert key now j.seen, wakeEvaluations = j.wakeEvaluations + 1 }
        fires = before /= Nothing && before /= Just now && maybe true (_ == now) w.when
      in
        if fires then recorded { queue = snoc recorded.queue (Deliver { instance: inst.id, event: w.event, cause, sender: Nothing, facts: [] }) }
        else recorded

  backwards path = path
    { direction = case path.direction of
        Along -> Against
        Against -> Along
    }

-- | The pairs a waking fact can read: those of the waking facts' relations,
-- | in the host's order. Empty for an ensemble with no wakes.
wakeProjection :: Ensemble -> Ground -> Array Pair
wakeProjection ensemble ground =
  if null relations then [] else filter (\p -> p.relation `elem` relations) ground.pairs
  where
  relations = nub (map (_.path.relation) (filter (\d -> maybe false (const true) d.wake) ensemble.derived))

-- | Has the host handed over a ground in which a waking fact could read
-- | something different? Compared, pair by pair, with the projection kept
-- | from the last ground: one pass over the waking relations' pairs, which a
-- | full sweep of wakes would make once per instance. A host that lists the
-- | same pairs in another order is taken to have changed them; that costs one
-- | full sweep and changes no wake.
noteGround :: Ensemble -> Ground -> Joint -> Joint
noteGround ensemble ground joint =
  let projection = wakeProjection ensemble ground
  in if null projection && null joint.wakeGround then joint
     else if projection == joint.wakeGround then joint
     else joint { wakeGround = projection, groundDirty = true }

-- | Record every waking fact's value at seating, so that a wake fires on a
-- | change and not on the first look.
noteWakes :: Ensemble -> Index -> Joint -> Joint
noteWakes ensemble ix joint = foldl note joint do
  inst <- sortBy (comparing _.id) ix.ground.instances
  d <- filter (\d -> d.role == inst.role && maybe false (const true) d.wake) ensemble.derived
  pure (Tuple inst d)
  where
  note j (Tuple inst d) = j { seen = Map.insert (Tuple inst.id d.fact) (evaluate ix j inst.id d).value j.seen, wakeEvaluations = j.wakeEvaluations + 1 }

-- =============================================================================
-- Settling
-- =============================================================================

-- | What a host that is a pure function can do: run to rest, performing every
-- | command with `perform`, which may change the host's own value `h` (and
-- | so the ground). Stops with `Left` after `fuel` commands, because a ripple
-- | that does not come to rest is a finding, not a hang.
type Settled h =
  { joint :: Joint
  , host :: h
  }

settle
  :: forall h
   . Ensemble
  -> Machines
  -> (h -> Ground)
  -> (h -> Line -> Tuple h (Maybe EventId))
  -> Int
  -> h
  -> Joint
  -> Either (Settled h) (Settled h)
settle ensemble machines groundOf perform = go
  where
  go fuel host joint = case advance ensemble machines (groundOf host) joint of
    AtRest rested -> Right { joint: rested, host }
    Owes line owing
      | fuel <= 0 -> Left { joint: owing, host }
      | otherwise ->
          let Tuple host' reply = perform host line
          in go (fuel - 1) host' (answer ensemble machines (groundOf host') line.number reply owing)

-- | How a watched run ended.
data Ending h
  = Rested (Settled h)
  | OutOfFuel (Settled h)
  | Cycled (Settled h) Cycle

-- | Lines `first` to `last` of the trace repeat for ever: before `first`
-- | and again after `last`, the joint state was the same.
type Cycle =
  { first :: Int
  , last :: Int
  , instances :: Array InstanceId
  , commands :: Array CommandId
  }

-- | `settle`, watching for a joint state that repeats.
-- |
-- | Each time a command is owed, the joint state is compared with every
-- | earlier one: the instances' states, what each waking fact last saw, the
-- | queue, what is held and outstanding (all without the causes, which only
-- | ever grow), the command owed, and a fingerprint of the ground. If it was
-- | seen before, the lines since then will be issued again, and again: the run
-- | stops with `Cycled`. The states are compared exactly; the ground by its
-- | fingerprint. A repeat is a cycle only for a host whose answers depend on
-- | nothing but the ground it reports, which a dry host's do; a host with
-- | memory the ground does not show (retry three times, then give up) is told
-- | of a cycle it would have left.
settleWatching
  :: forall h
   . Ensemble
  -> Machines
  -> (h -> Ground)
  -> (h -> Line -> Tuple h (Maybe EventId))
  -> Int
  -> h
  -> Joint
  -> Ending h
settleWatching ensemble machines groundOf perform = go Map.empty
  where
  go seen fuel host joint =
    let ground = groundOf host
    in case advance ensemble machines ground joint of
      AtRest rested -> Rested { joint: rested, host }
      Owes line owing ->
        let
          key = keyOf ground line owing
          earlier = fromMaybe [] (Map.lookup key seen)
          same = find (\e -> e.current == owing.current && e.wakes == owing.seen) earlier
        in
          case same of
            Just e ->
              let
                lines = Array.slice (e.line - 1) (line.number - 1) owing.trace
              in
                Cycled { joint: owing, host }
                  { first: e.line
                  , last: line.number - 1
                  , instances: sort (nub (map _.instance lines))
                  , commands: nub (map _.command lines)
                  }
            Nothing
              | fuel <= 0 -> OutOfFuel { joint: owing, host }
              | otherwise ->
                  let
                    seen' = Map.insert key (snoc earlier { line: line.number, current: owing.current, wakes: owing.seen }) seen
                    Tuple host' reply = perform host line
                  in
                    go seen' (fuel - 1) host' (answer ensemble machines (groundOf host') line.number reply owing)

  keyOf ground line j = joinWith "|"
    [ show j.stateHash
    , show (seenHash j.seen)
    , show (groundHash ground)
    , unInstance line.instance <> " " <> unCommand line.command
    , joinWith ";" (map (itemKey j) j.queue)
    , joinWith ";" (map (\(Tuple i ds) -> unInstance i <> ":" <> joinWith "," (map deliveryKey ds)) (Map.toUnfoldable j.held :: Array (Tuple InstanceId (Array Delivery))))
    , joinWith ";" (map (\(Tuple i k) -> unInstance i <> ":" <> show k) (filter (\(Tuple _ k) -> k /= 0) (Map.toUnfoldable j.outstanding)))
    ]

  itemKey j = case _ of
    Perform n -> maybe "?" (\l -> "p " <> unInstance l.instance <> " " <> unCommand l.command) (index j.trace (n - 1))
    Deliver d -> "d " <> deliveryKey d

  deliveryKey d = unInstance d.instance <> " " <> unEvent d.event
    <> maybe "" (\s -> " " <> unInstance s.instance <> " " <> show s.route) d.sender
    <> joinWith "" (map (\(Tuple (FactId f) v) -> " " <> f <> "=" <> show v) d.facts)

-- =============================================================================
-- Fingerprints
-- =============================================================================

-- | A hash of one instance in one state. The joint's `stateHash` is the xor
-- | of these over every instance, kept as states change.
stateKey :: InstanceId -> StateId -> Int
stateKey (InstanceId i) (StateId s) = hashString (i <> "\x0000" <> s)

seenHash :: Map (Tuple InstanceId FactId) Boolean -> Int
seenHash = foldl (\h b -> h * 31 + (if b then 1 else 2)) 7 <<< Array.fromFoldable <<< Map.values

-- | The ground's facts, in the host's order: pair facts and instance facts.
groundHash :: Ground -> Int
groundHash ground = foldl pairHash (foldl instanceHash 17 ground.instances) ground.pairs
  where
  pairHash h p = foldl (\h' (Tuple _ v) -> h' * 31 + (if v then 1 else 2)) (h * 31 + 3) p.facts
  instanceHash h i = foldl (\h' (Tuple _ v) -> h' * 31 + valueHash v) (h * 31 + 5) i.facts
  valueHash = case _ of
    VBoolean b -> if b then 1 else 2
    VNumber n -> hashString (show n)
    VString s -> hashString s

hashString :: String -> Int
hashString = foldl (\h c -> (h * 31 + toCharCode c) `xor` 0) 5381 <<< toCharArray

unInstance :: InstanceId -> String
unInstance (InstanceId i) = i

unCommand :: CommandId -> String
unCommand (CommandId c) = c

unEvent :: EventId -> String
unEvent (EventId e) = e

-- =============================================================================
-- Worlds
-- =============================================================================

stateOf :: Joint -> InstanceId -> Maybe StateId
stateOf joint who = Map.lookup who joint.current

-- | Every instance's current state, by id.
statesOf :: Joint -> Array (Tuple InstanceId StateId)
statesOf joint = Map.toUnfoldable joint.current

-- | The world an instance's guard reads, outside any delivery: what a host
-- | asks before it offers a person a button (a preflight).
worldOf :: Ensemble -> Machines -> Ground -> Joint -> InstanceId -> Maybe World
worldOf ensemble machines ground joint who = do
  let ix = indexGround ground
  inst <- lookupInstance ix who
  pure (worldFor ensemble machines ix joint inst Nothing)

worldFor :: Ensemble -> Machines -> Index -> Joint -> Instance -> Maybe Delivery -> World
worldFor ensemble machines ix joint inst delivery = case Map.lookup inst.role machines of
  Nothing -> { config: Map.empty, facts: Map.empty }
  Just spec ->
    let
      configured = foldl (\w (Tuple k v) -> setConfig k v w) (worldFrom spec) inst.config
      hosted = foldl (\w (Tuple k v) -> setFact k v w) configured inst.facts
      derived = foldl (\w d -> setFact d.fact (VBoolean (evaluate ix joint inst.id d).value) w) hosted (derivedFor ensemble inst.role)
      cleared = foldl (\w f -> setFact f (VBoolean false) w) derived (deliveryFacts ensemble inst.role)
      routed = foldl (\w (Tuple f v) -> setFact f (VBoolean v) w) cleared (deliverySettings ensemble ix inst.id delivery)
    in
      foldl (\w (Tuple f v) -> setFact f (VBoolean v) w) routed (maybe [] _.facts delivery)

-- | The facts this delivery sets on its receiver, from the pair joining
-- | receiver and sender.
deliverySettings :: Ensemble -> Index -> InstanceId -> Maybe Delivery -> Array (Tuple FactId Boolean)
deliverySettings ensemble ix receiver = case _ of
  Just { sender: Just s } -> case index ensemble.routes s.route of
    Just route ->
      let
        pair = map (\(Tuple _ p) -> p) (find (\(Tuple other _) -> other == s.instance) (reachedPairs ix (flipped route.path) receiver))
      in
        map (\setting -> Tuple setting.fact (maybe false (pairFact setting.pair) pair)) route.set
    Nothing -> []
  _ -> []
  where
  -- From the receiver back to the sender: the route's path, reversed.
  flipped path = path
    { direction = case path.direction of
        Along -> Against
        Against -> Along
    }

-- | A derived fact's value at an instance, and what it was computed from.
evaluate :: Index -> Joint -> InstanceId -> Derived -> Reading
evaluate ix joint self d =
  { fact: d.fact, value, over: candidates, from: if null wanted then [] else map cite cited }
  where
  candidates = map (\(Tuple i _) -> i) (filter (holdsFor d.whose) (reachedPairs ix d.path self))
  wanted = fromMaybe [] d.states
  member i = case d.states of
    Nothing -> true
    Just ss -> maybe false (_ `elem` ss) (Map.lookup i joint.current)
  inSet = filter member candidates
  outSet = filter (not <<< member) candidates
  value = case d.quantifier of
    Every -> null outSet
    Some -> not (null inSet)
    None -> null inSet
  -- The instances the value depended on: the ones that make it what it is.
  cited = case d.quantifier, value of
    Every, true -> candidates
    Every, false -> outSet
    Some, true -> inSet
    Some, false -> candidates
    None, true -> candidates
    None, false -> inSet
  inStates s = case d.states of
    Nothing -> true
    Just ss -> s `elem` ss
  cite i = { instance: i, cause: enteredMembership joint i inStates }

-- | The cause that brought an instance into its current membership of a set
-- | of states: the earliest entry of the run of entries, ending now, that are
-- | all in the set or all out of it.
enteredMembership :: Joint -> InstanceId -> (StateId -> Boolean) -> Cause
enteredMembership joint i inStates = case Map.lookup i joint.history of
  Nothing -> Seated
  Just entries -> case Array.last entries of
    Nothing -> Seated
    Just now ->
      let
        membership = inStates now.state
        run = takeWhile (\e -> inStates e.state == membership) (reverse entries)
      in
        maybe Seated _.cause (Array.last run)

-- | What the guards evaluated for this (state, event) read of the derived
-- | facts: every case tried, up to and including the one that matched.
readsOf :: Ensemble -> Machines -> Index -> Joint -> Instance -> World -> StateId -> EventId -> Array Reading
readsOf ensemble machines ix joint inst world here event = case Map.lookup inst.role machines >>= \spec -> ruleFor spec here event of
  Nothing -> []
  Just rule ->
    let
      tried = takeThrough (\c -> maybe true (evalGuard world) c.when) rule.cases
      read = nub (foldMap (\c -> maybe [] factsOfGuard c.when) tried)
    in
      catMaybes (map (\f -> map (evaluate ix joint inst.id) (find (\d -> d.fact == f) (derivedFor ensemble inst.role))) read)
  where
  takeThrough p xs = case Array.findIndex p xs of
    Just i -> Array.take (i + 1) xs
    Nothing -> xs

factsOfGuard :: Guard -> Array FactId
factsOfGuard = case _ of
  Holds e -> factsOfExpr e
  Not g -> factsOfGuard g
  And gs -> foldMap factsOfGuard gs
  Or gs -> foldMap factsOfGuard gs
  Cmp _ a b -> factsOfExpr a <> factsOfExpr b

factsOfExpr :: Expr -> Array FactId
factsOfExpr = case _ of
  FactOf f -> [ f ]
  _ -> []
