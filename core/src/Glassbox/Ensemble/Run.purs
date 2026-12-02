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
  , advance
  , answer
  , settle
  , Settled
  , stateOf
  , statesOf
  , worldOf
  , readsOf
  , causeText
  ) where

import Prelude

import Data.Array (catMaybes, concatMap, elem, filter, find, foldl, index, length, nub, null, reverse, snoc, sort, sortBy, takeWhile, uncons)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldMap)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Glassbox.Ensemble
  ( Derived
  , Direction(..)
  , Ensemble
  , Ground
  , Instance
  , InstanceId
  , Machines
  , Pair
  , Path
  , Quantifier(..)
  , Route
  , deliveryFacts
  , derivedFor
  , holdsOn
  )
import Glassbox.Run (World, evalGuard, setConfig, setFact, step, worldFrom)
import Glassbox.Spec (CommandId, EventId, Expr(..), FactId, Guard(..), Outcome(..), StateId, Value(..), entryOf, ruleFor)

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

type Delivery =
  { instance :: InstanceId
  , event :: EventId
  , cause :: Cause
  , sender :: Maybe Sender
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

type Joint =
  { history :: Map InstanceId (Array Entry)
  , queue :: Array Item
  , held :: Map InstanceId (Array Delivery)
  , outstanding :: Map InstanceId Int
  , trace :: Array Line
  , notes :: Array Note
  }

-- | Where `advance` stopped: everything at rest, or a command the host owes.
data Progress
  = AtRest Joint
  | Owes Line Joint

-- =============================================================================
-- Seating
-- =============================================================================

-- | Put every instance of the ground in its state (the seat given, or its
-- | machine's initial state) and owe its entry commands. Instances are taken
-- | in role order, then by id.
seat :: Ensemble -> Machines -> Ground -> Array (Tuple InstanceId StateId) -> Joint
seat ensemble machines ground seats = foldl seatOne empty (ordered ensemble ground.instances)
  where
  empty = { history: Map.empty, queue: [], held: Map.empty, outstanding: Map.empty, trace: [], notes: [] }
  seats' = Map.fromFoldable seats
  seatOne joint inst = case Map.lookup inst.role machines of
    Nothing -> joint
    Just spec ->
      let
        state = fromMaybe spec.initial (Map.lookup inst.id seats')
        joint' = joint { history = Map.insert inst.id [ { state, cause: Seated } ] joint.history }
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
inject who event joint =
  joint { queue = snoc joint.queue (Deliver { instance: who, event, cause: Injected, sender: Nothing }) }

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
  go joint = case uncons joint.queue of
    Nothing -> AtRest joint
    Just { head: Perform n, tail } -> case index joint.trace (n - 1) of
      Just line -> Owes line (joint { queue = tail })
      Nothing -> go (joint { queue = tail })
    Just { head: Deliver d, tail } -> go (deliver ensemble machines ground d (joint { queue = tail }))

deliver :: Ensemble -> Machines -> Ground -> Delivery -> Joint -> Joint
deliver ensemble machines ground d joint = case lookupInstance ground d.instance, currentState joint d.instance of
  Just inst, Just here -> case Map.lookup inst.role machines of
    Nothing -> joint
    Just spec ->
      let
        world = worldFor ensemble machines ground joint inst (Just d)
        Tuple next record = step spec world here d.event
        reads = readsOf ensemble machines ground joint inst world here d.event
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
              moved = noted { history = Map.alter (Just <<< (_ `snoc` { state: next, cause: d.cause }) <<< fromMaybe []) d.instance noted.history }
              owed = owe d.instance d.cause via reads record.commands moved
            in
              comeToRest d.instance owed
  _, _ -> joint

-- | The host's answer to command `n`: queue the answer to the instance that
-- | issued it, then every route on that command, in file order, to its
-- | receivers by id.
answer :: Ensemble -> Machines -> Ground -> Int -> Maybe EventId -> Joint -> Joint
answer ensemble _machines ground n reply joint = case index joint.trace (n - 1) of
  Nothing -> joint
  Just line -> case lookupInstance ground line.instance of
    Nothing -> joint
    Just inst ->
      let
        settled = joint { outstanding = Map.alter (map (\k -> max 0 (k - 1))) line.instance joint.outstanding }
        own = case reply of
          Just event -> [ Deliver { instance: line.instance, event, cause: After n, sender: Nothing } ]
          Nothing -> []
        routed = concatMap (routeOut inst line) (Array.mapWithIndex Tuple ensemble.routes)
        queued = settled { queue = settled.queue <> own <> routed }
      in
        case reply of
          Nothing -> comeToRest line.instance queued
          Just _ -> queued
  where
  routeOut inst line (Tuple i route) =
    if route.role == inst.role && route.command == line.command && answeredBy route then
      map
        (\receiver -> Deliver { instance: receiver, event: route.event, cause: After n, sender: Just { instance: inst.id, route: i } })
        (reached ground route.path inst.id)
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

-- =============================================================================
-- Worlds
-- =============================================================================

stateOf :: Joint -> InstanceId -> Maybe StateId
stateOf = currentState

currentState :: Joint -> InstanceId -> Maybe StateId
currentState joint who = map _.state (Map.lookup who joint.history >>= Array.last)

-- | Every instance's current state, by id.
statesOf :: Joint -> Array (Tuple InstanceId StateId)
statesOf joint = Map.toUnfoldable (Map.mapMaybe (map _.state <<< Array.last) joint.history)

-- | The world an instance's guard reads, outside any delivery: what a host
-- | asks before it offers a person a button (a preflight).
worldOf :: Ensemble -> Machines -> Ground -> Joint -> InstanceId -> Maybe World
worldOf ensemble machines ground joint who = do
  inst <- lookupInstance ground who
  pure (worldFor ensemble machines ground joint inst Nothing)

worldFor :: Ensemble -> Machines -> Ground -> Joint -> Instance -> Maybe Delivery -> World
worldFor ensemble machines ground joint inst delivery = case Map.lookup inst.role machines of
  Nothing -> { config: Map.empty, facts: Map.empty }
  Just spec ->
    let
      configured = foldl (\w (Tuple k v) -> setConfig k v w) (worldFrom spec) inst.config
      hosted = foldl (\w (Tuple k v) -> setFact k v w) configured inst.facts
      derived = foldl (\w d -> setFact d.fact (VBoolean (evaluate ground joint inst.id d).value) w) hosted (derivedFor ensemble inst.role)
      cleared = foldl (\w f -> setFact f (VBoolean false) w) derived (deliveryFacts ensemble inst.role)
    in
      foldl (\w (Tuple f v) -> setFact f (VBoolean v) w) cleared (deliverySettings ensemble ground inst.id delivery)

-- | The facts this delivery sets on its receiver, from the pair joining
-- | receiver and sender.
deliverySettings :: Ensemble -> Ground -> InstanceId -> Maybe Delivery -> Array (Tuple FactId Boolean)
deliverySettings ensemble ground receiver = case _ of
  Just { sender: Just s } -> case index ensemble.routes s.route of
    Just route ->
      let
        pair = find (joins route.path) ground.pairs
        joins path p = p.relation == path.relation && case path.direction of
          Along -> p.from == s.instance && p.to == receiver
          Against -> p.from == receiver && p.to == s.instance
      in
        map (\setting -> Tuple setting.fact (maybe false (pairFact setting.pair) pair)) route.set
    Nothing -> []
  _ -> []
  where
  pairFact pf p = maybe false (\(Tuple _ v) -> v) (find (\(Tuple k _) -> k == pf) p.facts)

-- | The instances a path reaches from one instance, by id.
reached :: Ground -> Path -> InstanceId -> Array InstanceId
reached ground path from = sort (nub (map other (filter starts ground.pairs)))
  where
  starts p = p.relation == path.relation && case path.direction of
    Along -> p.from == from
    Against -> p.to == from
  other p = case path.direction of
    Along -> p.to
    Against -> p.from

-- | The pairs a path follows from one instance, with the instance each
-- | reaches.
reachedPairs :: Ground -> Path -> InstanceId -> Array (Tuple InstanceId Pair)
reachedPairs ground path from = sortBy (comparing (\(Tuple i _) -> i)) (map withOther (filter starts ground.pairs))
  where
  starts p = p.relation == path.relation && case path.direction of
    Along -> p.from == from
    Against -> p.to == from
  withOther p = Tuple (case path.direction of
    Along -> p.to
    Against -> p.from) p

-- | A derived fact's value at an instance, and what it was computed from.
evaluate :: Ground -> Joint -> InstanceId -> Derived -> Reading
evaluate ground joint self d =
  { fact: d.fact, value, over: candidates, from: if null wanted then [] else map cite cited }
  where
  candidates = map (\(Tuple i _) -> i) (filter chosen (reachedPairs ground d.path self))
  chosen (Tuple _ p) = case d.whose of
    Nothing -> true
    Just pf -> maybe false (\(Tuple _ v) -> v) (find (\(Tuple k _) -> k == pf) p.facts)
  wanted = fromMaybe [] d.states
  member i = case d.states of
    Nothing -> true
    Just ss -> maybe false (_ `elem` ss) (currentState joint i)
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
enteredMembership joint i inStates = case Map.lookup i joint.history >>= Array.last of
  Nothing -> Seated
  Just now ->
    let
      membership = inStates now.state
      run = takeWhile (\e -> inStates e.state == membership) (reverse (fromMaybe [] (Map.lookup i joint.history)))
    in
      maybe Seated _.cause (Array.last run)

-- | What the guards evaluated for this (state, event) read of the derived
-- | facts: every case tried, up to and including the one that matched.
readsOf :: Ensemble -> Machines -> Ground -> Joint -> Instance -> World -> StateId -> EventId -> Array Reading
readsOf ensemble machines ground joint inst world here event = case Map.lookup inst.role machines >>= \spec -> ruleFor spec here event of
  Nothing -> []
  Just rule ->
    let
      tried = takeThrough (\c -> maybe true (evalGuard world) c.when) rule.cases
      read = nub (foldMap (\c -> maybe [] factsOfGuard c.when) tried)
    in
      catMaybes (map (\f -> map (evaluate ground joint inst.id) (find (\d -> d.fact == f) (derivedFor ensemble inst.role))) read)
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

lookupInstance :: Ground -> InstanceId -> Maybe Instance
lookupInstance ground i = find (\inst -> inst.id == i) ground.instances
