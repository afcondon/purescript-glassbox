-- | Glassbox.Ensemble.Codec
-- |
-- | The ensemble's wire form, and the host's ground as a file.
-- |
-- | ```json
-- | { "glassbox-ensemble": 1
-- | , "id": "boiler", "title": "...", "notes": [ "..." ]
-- | , "roles":     [ { "id": "burner", "machine": "boiler-burner", "label": "..." } ]
-- | , "relations": [ { "id": "fired-by", "from": "heating", "to": "burner", "label": "...",
-- |                    "pair-facts": [ { "id": "...", "label": "..." } ] } ]
-- | , "routes":    [ { "role": "heating", "command": "burner-on", "answered": "...",
-- |                    "event": "demand", "along": "fired-by",
-- |                    "set": [ { "fact": "...", "pair": "..." } ] } ]
-- | , "derived":   [ { "role": "burner", "fact": "heating-wants", "some": "fired-by"... } ]
-- | , "holding":   [ { "role": "package", "refusal": "busy" } ]
-- | }
-- | ```
-- |
-- | A path is written as one key naming its direction: `"along": "copy-of"`
-- | or `"against": "copy-of"`. A derived fact names its quantifier in
-- | `"quantifier"`, and its states in `"in"`.
-- |
-- | A future `glassbox-ensemble` version is refused outright, as a future
-- | machine version is.
-- |
-- | The ground (`parsePopulation`) is the host's, not the ensemble's: a file
-- | of it exists for fixtures and for the CLI, which runs an ensemble with a
-- | **dry host** described in the same file (`answers`, and pair facts that
-- | hold `until` a command is performed).
module Glassbox.Ensemble.Codec
  ( parseEnsemble
  , decodeEnsemble
  , encodeEnsemble
  , printEnsemble
  , printEnsemblePretty
  , Population
  , PairFactValue(..)
  , DryHost
  , parsePopulation
  , groundAt
  , groundAfter
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser as JP
import Data.Array (elem)
import Data.Set (Set)
import Data.Set as Set
import Data.Either (Either(..), note)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Int (fromNumber, toNumber)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Glassbox.Ensemble
  ( Derived
  , Direction(..)
  , Ensemble
  , Ground
  , Holding
  , InstanceId(..)
  , PairFactDecl
  , PairFactId(..)
  , Path
  , Quantifier(..)
  , RelationDecl
  , RelationId(..)
  , RoleDecl
  , RoleId(..)
  , Route
  , Setting
  , ensembleVersion
  , ensembleVersionFor
  )
import Glassbox.Spec (CommandId(..), ConfigId(..), EventId(..), FactId(..), RefusalId(..), StateId(..), Value(..))

-- =============================================================================
-- The ensemble
-- =============================================================================

parseEnsemble :: String -> Either String Ensemble
parseEnsemble text = JP.jsonParser text >>= decodeEnsemble

printEnsemble :: Ensemble -> String
printEnsemble = J.stringify <<< encodeEnsemble

printEnsemblePretty :: Ensemble -> String
printEnsemblePretty = J.stringifyWithIndent 2 <<< encodeEnsemble

encodeEnsemble :: Ensemble -> Json
encodeEnsemble e = obj
  ( [ Tuple "glassbox-ensemble" (J.fromNumber (toNumber (ensembleVersionFor e)))
    , Tuple "id" (J.fromString e.id)
    , Tuple "title" (J.fromString e.title)
    ]
      <> (if e.notes == [] then [] else [ Tuple "notes" (J.fromArray (map J.fromString e.notes)) ])
      <>
        [ Tuple "roles" (J.fromArray (map role e.roles))
        , Tuple "relations" (J.fromArray (map relation e.relations))
        , Tuple "routes" (J.fromArray (map route e.routes))
        , Tuple "derived" (J.fromArray (map derived e.derived))
        , Tuple "holding" (J.fromArray (map holding e.holding))
        ]
  )
  where
  role (r :: RoleDecl) = obj [ Tuple "id" (str (unRole r.id)), Tuple "machine" (str r.machine), Tuple "label" (str r.label) ]
  relation (r :: RelationDecl) = obj
    ( [ Tuple "id" (str (unRelation r.id))
      , Tuple "from" (str (unRole r.from))
      , Tuple "to" (str (unRole r.to))
      , Tuple "label" (str r.label)
      ] <> (if r.pairFacts == [] then [] else [ Tuple "pair-facts" (J.fromArray (map pairFact r.pairFacts)) ])
    )
  pairFact (p :: PairFactDecl) = obj [ Tuple "id" (str (unPairFact p.id)), Tuple "label" (str p.label) ]
  route (r :: Route) = obj
    ( [ Tuple "role" (str (unRole r.role))
      , Tuple "command" (str (unCommand r.command))
      ]
        <> maybe [] (\a -> [ Tuple "answered" (str (unEvent a)) ]) r.answered
        <> [ Tuple "event" (str (unEvent r.event)) ]
        <> path r.path
        <> maybe [] (\w -> [ Tuple "where" (str (unPairFact w)) ]) r.whose
        <> (if r.set == [] then [] else [ Tuple "set" (J.fromArray (map setting r.set)) ])
    )
  setting (s :: Setting) = obj [ Tuple "fact" (str (unFact s.fact)), Tuple "pair" (str (unPairFact s.pair)) ]
  derived (d :: Derived) = obj
    ( [ Tuple "role" (str (unRole d.role))
      , Tuple "fact" (str (unFact d.fact))
      , Tuple "quantifier" (str (quantifierText d.quantifier))
      ]
        <> path d.path
        <> maybe [] (\w -> [ Tuple "where" (str (unPairFact w)) ]) d.whose
        <> maybe [] (\ss -> [ Tuple "in" (J.fromArray (map (str <<< unState) ss)) ]) d.states
        <> maybe [] (\w -> [ Tuple "wakes" (obj ([ Tuple "event" (str (unEvent w.event)) ] <> maybe [] (\b -> [ Tuple "when" (J.fromBoolean b) ]) w.when)) ]) d.wake
    )
  holding (h :: Holding) = obj [ Tuple "role" (str (unRole h.role)), Tuple "refusal" (str (unRefusal h.refusal)) ]
  path (p :: Path) = [ Tuple (directionText p.direction) (str (unRelation p.relation)) ]
  str = J.fromString

decodeEnsemble :: Json -> Either String Ensemble
decodeEnsemble json = do
  o <- note "an ensemble is a JSON object" (J.toObject json)
  version <- note "glassbox-ensemble: the format version, a number" (Object.lookup "glassbox-ensemble" o >>= J.toNumber)
  when (version > toNumber ensembleVersion) (Left ("glassbox-ensemble: format version " <> show version <> "; this build reads " <> show ensembleVersion))
  id <- requiredString o "id"
  notes <- listOf o "notes" (note "a note is a string" <<< J.toString)
  roles <- listOf o "roles" role
  relations <- listOf o "relations" relation
  routes <- listOf o "routes" route
  derived <- listOf o "derived" derivedFact
  holding <- listOf o "holding" holdingOf
  let
    read =
      { version: fromMaybe 1 (fromNumber version)
      , id
      , title: fromMaybe id (stringAt o "title")
      , notes
      , roles
      , relations
      , routes
      , derived
      , holding
      }
  pure (read { version = max 1 (ensembleVersionFor read) })
  where
  role j = do
    o <- object "a role" j
    id <- requiredString o "id"
    machine <- requiredString o "machine"
    pure { id: RoleId id, machine, label: fromMaybe id (stringAt o "label") }
  relation j = do
    o <- object "a relation" j
    id <- requiredString o "id"
    from <- requiredString o "from"
    to <- requiredString o "to"
    pairFacts <- listOf o "pair-facts" \pj -> do
      po <- object "a pair fact" pj
      pid <- requiredString po "id"
      pure { id: PairFactId pid, label: fromMaybe pid (stringAt po "label") }
    pure { id: RelationId id, from: RoleId from, to: RoleId to, label: fromMaybe id (stringAt o "label"), pairFacts }
  route j = do
    o <- object "a route" j
    r <- requiredString o "role"
    command <- requiredString o "command"
    event <- requiredString o "event"
    path <- pathOf o
    set <- listOf o "set" \sj -> do
      so <- object "a setting" sj
      fact <- requiredString so "fact"
      pair <- requiredString so "pair"
      pure { fact: FactId fact, pair: PairFactId pair }
    pure
      { role: RoleId r
      , command: CommandId command
      , answered: map EventId (stringAt o "answered")
      , event: EventId event
      , path
      , whose: map PairFactId (stringAt o "where")
      , set
      }
  derivedFact j = do
    o <- object "a derived fact" j
    r <- requiredString o "role"
    fact <- requiredString o "fact"
    q <- requiredString o "quantifier"
    quantifier <- case q of
      "every" -> Right Every
      "some" -> Right Some
      "none" -> Right None
      other -> Left ("a derived fact's quantifier is every, some or none, not " <> other)
    path <- pathOf o
    states <- case Object.lookup "in" o of
      Nothing -> Right Nothing
      Just sj -> Just <$> (note "in: an array of state ids" (J.toArray sj) >>= traverse (map StateId <<< note "a state id is a string" <<< J.toString))
    wake <- case Object.lookup "wakes" o of
      Nothing -> Right Nothing
      Just wj -> do
        wo <- object "wakes" wj
        event <- requiredString wo "event"
        pure (Just { event: EventId event, when: Object.lookup "when" wo >>= J.toBoolean })
    pure { role: RoleId r, fact: FactId fact, quantifier, path, whose: map PairFactId (stringAt o "where"), states, wake }
  holdingOf j = do
    o <- object "a holding" j
    r <- requiredString o "role"
    refusal <- requiredString o "refusal"
    pure { role: RoleId r, refusal: RefusalId refusal }
  pathOf o = case stringAt o "along", stringAt o "against" of
    Just r, Nothing -> Right { direction: Along, relation: RelationId r }
    Nothing, Just r -> Right { direction: Against, relation: RelationId r }
    _, _ -> Left "a route or derived fact names exactly one of along or against"

-- =============================================================================
-- The ground as a file, with a dry host
-- =============================================================================

-- | A pair fact as a fixture states it: a constant, or true until the
-- | pair's first instance performs the command (the dry host's way of
-- | saying "moving the pin makes it stop needing to move").
data PairFactValue
  = Constant Boolean
  | Until CommandId

derive instance eqPairFactValue :: Eq PairFactValue

-- | A host that answers every performance of a command with the same event,
-- | wherever it is performed.
type DryHost =
  { answers :: Array (Tuple CommandId EventId)
  }

-- | A ground as a fixture file states it: instances with their seats, pairs
-- | with pair facts that may hold until a command, and a dry host. Events to
-- | put in from outside, in order, under `script`.
type Population =
  { instances :: Array
      { id :: InstanceId
      , role :: RoleId
      , seat :: Maybe StateId
      , config :: Array (Tuple ConfigId Value)
      , facts :: Array (Tuple FactId Value)
      }
  , pairs :: Array
      { relation :: RelationId
      , from :: InstanceId
      , to :: InstanceId
      , facts :: Array (Tuple PairFactId PairFactValue)
      }
  , host :: DryHost
  , script :: Array { instance :: InstanceId, event :: EventId, set :: Array (Tuple FactId Boolean) }
  }

parsePopulation :: String -> Either String Population
parsePopulation text = do
  json <- JP.jsonParser text
  o <- note "a population is a JSON object" (J.toObject json)
  instances <- listOf o "instances" \j -> do
    io <- object "an instance" j
    id <- requiredString io "id"
    r <- requiredString io "role"
    config <- valuesAt io "config" ConfigId
    facts <- valuesAt io "facts" FactId
    pure { id: InstanceId id, role: RoleId r, seat: map StateId (stringAt io "seat"), config, facts }
  pairs <- listOf o "pairs" \j -> do
    po <- object "a pair" j
    relation <- requiredString po "relation"
    from <- requiredString po "from"
    to <- requiredString po "to"
    facts <- case Object.lookup "facts" po >>= J.toObject of
      Nothing -> Right []
      Just fo -> traverse pairFactValue (Object.toUnfoldable fo)
    pure { relation: RelationId relation, from: InstanceId from, to: InstanceId to, facts }
  answers <- case Object.lookup "answers" o >>= J.toObject of
    Nothing -> Right []
    Just ao -> traverse (\(Tuple k v) -> map (\e -> Tuple (CommandId k) (EventId e)) (note ("answers." <> k <> ": an event id") (J.toString v))) (Object.toUnfoldable ao)
  script <- listOf o "script" \j -> do
    so <- object "a scripted event" j
    i <- requiredString so "instance"
    e <- requiredString so "event"
    set <- case Object.lookup "set" so >>= J.toObject of
      Nothing -> Right []
      Just fo -> traverse (\(Tuple k v) -> map (Tuple (FactId k)) (note ("script set." <> k <> ": true or false") (J.toBoolean v))) (Object.toUnfoldable fo)
    pure { instance: InstanceId i, event: EventId e, set }
  pure { instances, pairs, host: { answers }, script }
  where
  pairFactValue (Tuple k v) = case J.toBoolean v of
    Just b -> Right (Tuple (PairFactId k) (Constant b))
    Nothing -> case J.toObject v >>= \u -> Object.lookup "until" u >>= J.toString of
      Just c -> Right (Tuple (PairFactId k) (Until (CommandId c)))
      Nothing -> Left ("pair fact " <> k <> ": true, false or {\"until\": <command>}")
  valuesAt :: forall k. Object.Object Json -> String -> (String -> k) -> Either String (Array (Tuple k Value))
  valuesAt io key wrap = case Object.lookup key io >>= J.toObject of
    Nothing -> Right []
    Just vo -> traverse (\(Tuple k v) -> map (Tuple (wrap k)) (valueOf v)) (Object.toUnfoldable vo)
  valueOf v = case J.toBoolean v, J.toNumber v, J.toString v of
    Just b, _, _ -> Right (VBoolean b)
    _, Just n, _ -> Right (VNumber n)
    _, _, Just s -> Right (VString s)
    _, _, _ -> Left "a value is a boolean, number or string"

-- | The ground a population stands for, once these (instance, command)
-- | performances have happened: an `until` pair fact is false once the
-- | pair's first instance has performed its command.
groundAt :: Population -> Array (Tuple InstanceId CommandId) -> Ground
groundAt population performed = groundWith population (\done -> done `elem` performed)

-- | `groundAt`, for a host that keeps what has been performed as a set. The
-- | array form searches the whole of `performed` for every `until` pair at
-- | every step, which grows with the run.
groundAfter :: Population -> Set (Tuple InstanceId CommandId) -> Ground
groundAfter population performed = groundWith population (\done -> Set.member done performed)

groundWith :: Population -> (Tuple InstanceId CommandId -> Boolean) -> Ground
groundWith population wasPerformed =
  { instances: map (\i -> { id: i.id, role: i.role, config: i.config, facts: i.facts }) population.instances
  , pairs: map pair population.pairs
  }
  where
  pair p = { relation: p.relation, from: p.from, to: p.to, facts: map (fact p.from) p.facts }
  fact from (Tuple k v) = case v of
    Constant b -> Tuple k b
    Until c -> Tuple k (not (wasPerformed (Tuple from c)))

-- =============================================================================
-- Helpers
-- =============================================================================

obj :: Array (Tuple String Json) -> Json
obj = J.fromObject <<< Object.fromFoldable

object :: String -> Json -> Either String (Object.Object Json)
object what = note (what <> " is a JSON object") <<< J.toObject

stringAt :: Object.Object Json -> String -> Maybe String
stringAt o k = Object.lookup k o >>= J.toString

requiredString :: Object.Object Json -> String -> Either String String
requiredString o k = note (k <> ": a string is required") (stringAt o k)

listOf :: forall a. Object.Object Json -> String -> (Json -> Either String a) -> Either String (Array a)
listOf o k decode = case Object.lookup k o of
  Nothing -> Right []
  Just arr -> case J.toArray arr of
    Nothing -> Left (k <> ": an array")
    Just items -> traverse decode items

directionText :: Direction -> String
directionText = case _ of
  Along -> "along"
  Against -> "against"

quantifierText :: Quantifier -> String
quantifierText = case _ of
  Every -> "every"
  Some -> "some"
  None -> "none"

unRole :: RoleId -> String
unRole (RoleId r) = r

unRelation :: RelationId -> String
unRelation (RelationId r) = r

unPairFact :: PairFactId -> String
unPairFact (PairFactId r) = r

unCommand :: CommandId -> String
unCommand (CommandId r) = r

unEvent :: EventId -> String
unEvent (EventId r) = r

unFact :: FactId -> String
unFact (FactId r) = r

unState :: StateId -> String
unState (StateId r) = r

unRefusal :: RefusalId -> String
unRefusal (RefusalId r) = r
