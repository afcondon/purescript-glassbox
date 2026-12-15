-- | Glassbox.Ensemble.Lint
-- |
-- | The checks at the boundary for an ensemble, as `Glassbox.Lint` is for a
-- | machine: a name that does not resolve is rejected, and a shape that is
-- | probably not what somebody meant is warned about. Each machine is linted
-- | on its own as well (`lintAll`), because an ensemble of broken machines is
-- | not repaired by being an ensemble.
-- |
-- | Rejected:
-- |
-- |   * a role whose machine is not given; a relation, route, derived fact or
-- |     holding that names an undeclared role;
-- |   * a route whose command is not one of its role's machine's commands, or
-- |     whose `answered` event is not one of its events; whose relation is not
-- |     declared, or does not start at the route's role in the direction
-- |     given; whose event is not an event of the receiving machine;
-- |   * a delivery fact (`set f from p`) that the receiving machine does not
-- |     declare as a truth, or whose pair fact the relation does not declare;
-- |   * a derived fact the role's machine does not declare as a truth; whose
-- |     relation does not start at the role; whose `where` the relation does
-- |     not declare; whose states are not states of the machine at the far end;
-- |     declared twice, or also set by a delivery;
-- |   * a holding whose refusal the role's machine does not declare.
-- |
-- | Warned:
-- |
-- |   * a routed event that some state of the receiver has no rule for (the
-- |     machine's own totality lint rejects that machine too; this says which
-- |     route meets the hole);
-- |   * a cycle of routes through roles. Not refused: the instance graph may
-- |     be acyclic though the role graph is not, and the portfolio's `copy`
-- |     routes to `copy` by design.
module Glassbox.Ensemble.Lint
  ( lintEnsemble
  , lintAll
  , reportRoles
  , reportRelations
  , checkGround
  , checkScript
  , checkInjection
  ) where

import Prelude

import Data.Array (any, catMaybes, concatMap, drop, elem, filter, find, findIndex, last, length, nub, snoc, take)
import Data.Either (Either(..))
import Data.Foldable (minimum)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Glassbox.Ensemble
  ( Direction(..)
  , Ensemble
  , Ground
  , PairFactId(..)
  , RelationId(..)
  , RoleId(..)
  , deliveryFacts
  , machinesFor
  , receivingRole
  , relationOf
  , sendingRole
  )
import Glassbox.Host (VocabularyReport, class Labels, reportAgainst)
import Glassbox.Lint (Finding, Severity(..), lint)
import Glassbox.Ensemble.Codec (Population)
import Glassbox.Spec (CommandId(..), EventId(..), FactId(..), Kind(..), RefusalId(..), Spec, StateId(..), eventIds, ruleFor, stateIds)
import Prim.RowList (class RowToList)
import Type.Proxy (Proxy)

-- | The ensemble's own findings, given the machines its roles name.
lintEnsemble :: Ensemble -> Array Spec -> Array Finding
lintEnsemble ensemble specs = case machinesFor ensemble specs of
  Left problems -> map (reject "roles") problems
  Right machines ->
    roles <> relations <> routes machines <> derived machines <> holding machines <> cycles
  where
  roles = map (\r -> reject "roles" ("the role " <> quoteRole r <> " is declared twice")) (repeated (map _.id ensemble.roles))
    <> map (\r -> reject "relations" ("the relation " <> quote r <> " is declared twice")) (repeated (map _.id ensemble.relations))

  declaredRole r = any (\d -> d.id == r) ensemble.roles

  relations = concatMap
    ( \r ->
        (if declaredRole r.from then [] else [ reject "relations" (quote r.id <> " starts at " <> quoteRole r.from <> ", which is not a declared role") ])
          <> (if declaredRole r.to then [] else [ reject "relations" (quote r.id <> " ends at " <> quoteRole r.to <> ", which is not a declared role") ])
    )
    ensemble.relations

  routes machines = concatMap (route machines) ensemble.routes

  route machines r =
    let
      name = quoteRole r.role <> " " <> quoteCommand r.command
      sender = Map.lookup r.role machines
      receiver = receivingRole ensemble r.path >>= \role -> Map.lookup role machines
      relation = relationOf ensemble r.path.relation
    in
      case sender of
        Nothing -> [ reject "routes" ("the route " <> name <> " is from " <> quoteRole r.role <> ", which is not a declared role") ]
        Just spec ->
          (if r.command `elem` map _.id spec.commands then [] else [ reject "routes" ("the route " <> name <> " names a command its machine does not declare") ])
            <> maybe [] (\a -> if a `elem` eventIds spec then [] else [ reject "routes" ("the route " <> name <> " is answered by " <> quoteEvent a <> ", which its machine does not declare") ]) r.answered
            <> case relation of
              Nothing -> [ reject "routes" ("the route " <> name <> " follows " <> quote r.path.relation <> ", which is not a declared relation") ]
              Just _ ->
                (if sendingRole ensemble r.path == Just r.role then [] else [ reject "routes" ("the route " <> name <> " follows " <> pathText r.path <> ", which does not start at " <> quoteRole r.role) ])
                  <> case receiver of
                    Nothing -> []
                    Just target ->
                      (if r.event `elem` eventIds target then [] else [ reject "routes" ("the route " <> name <> " delivers " <> quoteEvent r.event <> ", which the receiving machine " <> show target.id <> " does not declare") ])
                        <> map (\s -> warn "routes" ("the route " <> name <> " delivers " <> quoteEvent r.event <> ", which " <> quoteState s <> " of " <> show target.id <> " has no rule for"))
                          (if r.event `elem` eventIds target then filter (\s -> not (isJust (ruleFor target s r.event))) (stateIds target) else [])
                        <> concatMap (setting name target r.path) r.set
                        <> maybe [] (\w -> if pairFactDeclared r.path.relation w then [] else [ reject "routes" ("the route " <> name <> " follows only the pairs where " <> quotePair w <> " holds, which " <> quote r.path.relation <> " does not declare") ]) r.whose

  setting name target path s =
    (if declaredTruth target s.fact then [] else [ reject "routes" ("the route " <> name <> " sets " <> quoteFact s.fact <> ", which " <> show target.id <> " does not declare as a truth fact") ])
      <> (if pairFactDeclared path.relation s.pair then [] else [ reject "routes" ("the route " <> name <> " sets " <> quoteFact s.fact <> " from " <> quotePair s.pair <> ", which " <> quote path.relation <> " does not declare") ])

  derived machines =
    concatMap (derivedOne machines) ensemble.derived
      <> map (\(Tuple role f) -> reject "derived" (quoteFact f <> " of " <> quoteRole role <> " is derived twice")) (repeated (map (\d -> Tuple d.role d.fact) ensemble.derived))

  derivedOne machines d =
    let
      name = quoteFact d.fact <> " of " <> quoteRole d.role
    in
      case Map.lookup d.role machines of
        Nothing -> [ reject "derived" (name <> ": " <> quoteRole d.role <> " is not a declared role") ]
        Just spec ->
          (if declaredTruth spec d.fact then [] else [ reject "derived" (name <> " is not a truth fact its machine declares") ])
            <> (if d.fact `elem` deliveryFacts ensemble d.role then [ reject "derived" (name <> " is both derived and set by a delivery") ] else [])
            <> case relationOf ensemble d.path.relation of
              Nothing -> [ reject "derived" (name <> " ranges over " <> quote d.path.relation <> ", which is not a declared relation") ]
              Just _ ->
                (if sendingRole ensemble d.path == Just d.role then [] else [ reject "derived" (name <> " follows " <> pathText d.path <> ", which does not start at " <> quoteRole d.role) ])
                  <> maybe [] (\w -> if pairFactDeclared d.path.relation w then [] else [ reject "derived" (name <> " filters on " <> quotePair w <> ", which " <> quote d.path.relation <> " does not declare") ]) d.whose
                  <> wakeFindings name spec d
                  <> case receivingRole ensemble d.path >>= \role -> Map.lookup role machines of
                    Nothing -> []
                    Just far -> map (\s -> reject "derived" (name <> " names the state " <> quoteState s <> ", which " <> show far.id <> " does not declare")) (filter (\s -> not (s `elem` stateIds far)) (maybe [] identity d.states))

  wakeFindings name spec d = case d.wake of
    Nothing -> []
    Just w ->
      if not (w.event `elem` eventIds spec) then [ reject "derived" (name <> " wakes its instance with " <> quoteEvent w.event <> ", which its machine does not declare") ]
      else map (\s -> warn "derived" (name <> " wakes its instance with " <> quoteEvent w.event <> ", which " <> quoteState s <> " of " <> show spec.id <> " has no rule for"))
        (filter (\s -> not (isJust (ruleFor spec s w.event))) (stateIds spec))

  holding machines = concatMap
    ( \h -> case Map.lookup h.role machines of
        Nothing -> [ reject "holding" (quoteRole h.role <> " is not a declared role") ]
        Just spec -> if h.refusal `elem` map _.id spec.refusals then [] else [ reject "holding" (quoteRole h.role <> " holds on " <> quoteRefusal h.refusal <> ", which its machine does not declare") ]
    )
    ensemble.holding

  declaredTruth spec f = any (\d -> d.id == f && (d.kind == Just Truth || d.kind == Nothing)) spec.facts

  pairFactDeclared rel p = maybe false (\r -> any (\d -> d.id == p) r.pairFacts) (relationOf ensemble rel)

  -- A cycle of routes through roles. Few roles, so a walk from each.
  cycles =
    let
      edges = nub (catMaybes (map (\r -> map (Tuple r.role) (receivingRole ensemble r.path)) ensemble.routes))
      next role = nub (map (\(Tuple _ b) -> b) (filter (\(Tuple a _) -> a == role) edges))
      found = nub (catMaybes (map (\r -> cycleFrom next r.id) ensemble.roles))
    in
      map (\c -> warn "cycles" ("routes run in a cycle through the roles " <> joinWith " -> " (map quoteRole c) <> "; reported, not refused, since whether instances cycle depends on the pairs and the guards")) found

-- | The shortest cycle back to a role, as the roles it passes through, in a
-- | canonical rotation (starting from the least role) so each cycle is named
-- | once.
cycleFrom :: (RoleId -> Array RoleId) -> RoleId -> Maybe (Array RoleId)
cycleFrom next start = go [ [ start ] ] (Set.singleton start)
  where
  go paths seen = case paths of
    [] -> Nothing
    _ ->
      let
        extended = concatMap (\p -> map (snoc p) (next (lastOf p))) paths
        closed = find (\p -> lastOf p == start) extended
      in
        case closed of
          Just p -> Just (rotate (dropLast p))
          Nothing ->
            let
              fresh = filter (\p -> not (Set.member (lastOf p) seen)) extended
            in
              go fresh (Set.union seen (Set.fromFoldable (map lastOf fresh)))
  lastOf p = maybe start identity (last p)
  dropLast p = take (length p - 1) p
  rotate p = case minimum p >>= \m -> findIndex (_ == m) p of
    Nothing -> p
    Just i -> drop i p <> take i p

-- | Every machine's own findings, prefixed with its role, then the
-- | ensemble's.
lintAll :: Ensemble -> Array Spec -> Array (Tuple String (Array Finding))
lintAll ensemble specs =
  map (\r -> Tuple (unRole r.id <> " (" <> r.machine <> ")") (maybe [] lint (find (\s -> s.id == r.machine) specs))) ensemble.roles
    <> [ Tuple ensemble.id (lintEnsemble ensemble specs) ]

-- | Pin the alphabet: the roles a host declares it supplies, against the
-- | file, once at boot. `missing` is fatal: the file names a role the host
-- | has no instances for.
reportRoles :: forall r rl. RowToList r rl => Labels rl => Proxy r -> Ensemble -> VocabularyReport
reportRoles proxy ensemble = reportAgainst proxy (map (\r -> unRole r.id) ensemble.roles)

-- | And the relations it supplies pairs for.
reportRelations :: forall r rl. RowToList r rl => Labels rl => Proxy r -> Ensemble -> VocabularyReport
reportRelations proxy ensemble = reportAgainst proxy (map (\r -> unRelation r.id) ensemble.relations)

-- | A ground the file can run: every instance in a declared role, every pair
-- | in a declared relation joining instances of the roles it declares, every
-- | pair fact declared on its relation, no instance named twice.
checkGround :: Ensemble -> Ground -> Array String
checkGround ensemble ground =
  map (\i -> "the instance " <> show i <> " is named twice") (repeated (map _.id ground.instances))
    <> concatMap instanceProblems ground.instances
    <> concatMap pairProblems ground.pairs
  where
  roleOfInstance i = map _.role (find (\x -> x.id == i) ground.instances)
  instanceProblems i =
    if any (\r -> r.id == i.role) ensemble.roles then []
    else [ "the instance " <> show i.id <> " is in the role " <> show i.role <> ", which the file does not declare" ]
  pairProblems p = case relationOf ensemble p.relation of
    Nothing -> [ "a pair names the relation " <> show p.relation <> ", which the file does not declare" ]
    Just r ->
      end "first" p.from r.from p.relation
        <> end "second" p.to r.to p.relation
        <> map (\(Tuple f _) -> "the pair " <> show p.from <> " " <> show p.relation <> " " <> show p.to <> " has the pair fact " <> show f <> ", which the relation does not declare")
          (filter (\(Tuple f _) -> not (any (\d -> d.id == f) r.pairFacts)) p.facts)
  end which i role rel = case roleOfInstance i of
    Nothing -> [ "a pair of " <> show rel <> " names " <> show i <> ", which is not an instance" ]
    Just actual
      | actual == role -> []
      | otherwise -> [ "the " <> which <> " end of a pair of " <> show rel <> " is " <> show i <> ", a " <> show actual <> ", not a " <> show role ]

-- | The population's scripted events, before they run: each names an
-- | instance there is, and sets only delivery facts of its role. A fact no
-- | route sets is a host fact, and belongs with the instance's facts, where
-- | it holds for every step and not for one delivery.
checkScript :: Ensemble -> Population -> Array String
checkScript ensemble population = concatMap one population.script
  where
  one s = case find (\i -> i.id == s.instance) population.instances of
    Nothing -> [ "a scripted event goes to " <> show s.instance <> ", which is not an instance" ]
    Just i -> checkInjection ensemble i.role (map (\(Tuple f _) -> f) s.set)

-- | Facts an injected event may set on an instance of this role: delivery
-- | facts (those some route sets), and no others.
checkInjection :: Ensemble -> RoleId -> Array FactId -> Array String
checkInjection ensemble role facts =
  map (\f -> "an injected event sets " <> quoteFact f <> " on a " <> quoteRole role <> ", which no route of the ensemble sets: it is not a delivery fact, so give it as a fact of the instance")
    (filter (\f -> not (f `elem` deliveryFacts ensemble role)) facts)

-- =============================================================================

repeated :: forall a. Ord a => Array a -> Array a
repeated xs = nub (filter (\x -> length (filter (_ == x) xs) > 1) xs)

reject :: String -> String -> Finding
reject l m = { lint: l, severity: Reject, message: m }

warn :: String -> String -> Finding
warn l m = { lint: l, severity: Warn, message: m }

pathText :: { direction :: Direction, relation :: RelationId } -> String
pathText p = (case p.direction of
  Along -> "along "
  Against -> "against ") <> quote p.relation

quote :: RelationId -> String
quote (RelationId r) = "`" <> r <> "`"

quoteRole :: RoleId -> String
quoteRole (RoleId r) = "`" <> r <> "`"

quoteCommand :: CommandId -> String
quoteCommand (CommandId r) = "`" <> r <> "`"

quoteEvent :: EventId -> String
quoteEvent (EventId r) = "`" <> r <> "`"

quoteFact :: FactId -> String
quoteFact (FactId r) = "`" <> r <> "`"

quotePair :: PairFactId -> String
quotePair (PairFactId r) = "`" <> r <> "`"

quoteState :: StateId -> String
quoteState (StateId r) = "`" <> r <> "`"

quoteRefusal :: RefusalId -> String
quoteRefusal (RefusalId r) = "`" <> r <> "`"

unRole :: RoleId -> String
unRole (RoleId r) = r

unRelation :: RelationId -> String
unRelation (RelationId r) = r

