-- | Glassbox.Ensemble
-- |
-- | How instances of machines are joined. A **second artifact beside the
-- | machine**: it says which machines play which roles, how instances of
-- | them are related, which commands leaving one instance arrive as events at
-- | others, which facts of one instance are computed from the states of
-- | related ones, and which refusals mean "not now". It never says what any
-- | machine does; that stays in the machine, whose format, claim and
-- | acceptance criterion this does not touch.
-- |
-- | Written for the portfolio tool (`docs/kb/plans/glassbox-composition.md`),
-- | whose two machines run as hundreds of instances, and for the boiler the
-- | README had listed under "What is deliberately absent".
-- |
-- | ### Who owns what
-- |
-- | As with a machine, the vocabularies are owned by different people. The
-- | file declares **roles**, **relations** (with the **pair facts** a pair
-- | of related instances carries), **routes**, **derived facts** and
-- | **holding**. The host supplies the **ground**: which instances exist and
-- | in which role, with what config and facts, and which pairs are related,
-- | with what pair facts. Pairs are the host's data as facts are, and like
-- | facts they may change between steps.
-- |
-- | Like `Glassbox.Spec`, nothing here is a function, so an ensemble can be
-- | serialised, printed, linted and lowered.
module Glassbox.Ensemble
  ( RoleId(..)
  , RelationId(..)
  , PairFactId(..)
  , InstanceId(..)
  , Direction(..)
  , directionName
  , Quantifier(..)
  , quantifierName
  , RoleDecl
  , PairFactDecl
  , RelationDecl
  , Path
  , Setting
  , Route
  , Wake
  , Derived
  , Holding
  , Ensemble
  , ensembleVersion
  , requiredEnsembleVersion
  , ensembleVersionFor
  , Instance
  , Pair
  , Ground
  , Machines
  , machinesFor
  , roleOf
  , relationOf
  , receivingRole
  , sendingRole
  , deliveryFacts
  , derivedFor
  , holdsOn
  ) where

import Prelude

import Data.Array (any, filter, find, nub)
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Glassbox.Spec (CommandId, ConfigId, EventId, FactId, RefusalId, Spec, StateId, Value)

-- | The newest ensemble format this module reads. Separate from the machine
-- | format's version: neither file versions the other.
-- |
-- | Version 2 (2026-12-02, the portfolio's second round) added a `where` on a
-- | route and a `wakes` on a derived fact. A version 1 reader would ignore
-- | either and run a different ensemble without a word, which is exactly
-- | what a version exists to prevent; so a file using one is version 2, and
-- | a file using neither is still written as version 1.
ensembleVersion :: Int
ensembleVersion = 2

-- | The oldest version that can express this ensemble.
requiredEnsembleVersion :: Ensemble -> Int
requiredEnsembleVersion e =
  if any (isJust <<< _.whose) e.routes || any (isJust <<< _.wake) e.derived then 2 else 1

-- | The version to stamp: never below what the file claimed, never below
-- | what it uses (the machine format's rule, `Glassbox.Spec.versionFor`).
ensembleVersionFor :: Ensemble -> Int
ensembleVersionFor e = max e.version (requiredEnsembleVersion e)

newtype RoleId = RoleId String

derive newtype instance eqRoleId :: Eq RoleId
derive newtype instance ordRoleId :: Ord RoleId
derive newtype instance showRoleId :: Show RoleId

newtype RelationId = RelationId String

derive newtype instance eqRelationId :: Eq RelationId
derive newtype instance ordRelationId :: Ord RelationId
derive newtype instance showRelationId :: Show RelationId

newtype PairFactId = PairFactId String

derive newtype instance eqPairFactId :: Eq PairFactId
derive newtype instance ordPairFactId :: Ord PairFactId
derive newtype instance showPairFactId :: Show PairFactId

-- | One instance of a role, named by the host. Its order is the order of its
-- | text, and that order is the tie-break the ordering rule uses, so a host's
-- | listing order never decides anything.
newtype InstanceId = InstanceId String

derive newtype instance eqInstanceId :: Eq InstanceId
derive newtype instance ordInstanceId :: Ord InstanceId
derive newtype instance showInstanceId :: Show InstanceId

-- | Which way a relation is followed from an instance. A pair `(a, b)` of
-- | `copy-of` reads "a is a copy of b": `Along` from `a` reaches `b`, and
-- | `Against` from `b` reaches `a`. One relation then serves a route one way
-- | and a derived fact the other.
data Direction = Along | Against

derive instance eqDirection :: Eq Direction
derive instance ordDirection :: Ord Direction

directionName :: Direction -> String
directionName = case _ of
  Along -> "along"
  Against -> "against"

-- | The three closed forms a derived fact may take, and no more: every
-- | related instance is in the set, some is, none is.
data Quantifier = Every | Some | None

derive instance eqQuantifier :: Eq Quantifier
derive instance ordQuantifier :: Ord Quantifier

quantifierName :: Quantifier -> String
quantifierName = case _ of
  Every -> "every"
  Some -> "some"
  None -> "none"

-- | A role names the machine its instances run, by the machine's `id`.
type RoleDecl =
  { id :: RoleId
  , machine :: String
  , label :: String
  }

-- | A truth about one pair of related instances, supplied by the host.
type PairFactDecl =
  { id :: PairFactId
  , label :: String
  }

-- | A directed relation between two roles (possibly the same one).
type RelationDecl =
  { id :: RelationId
  , from :: RoleId
  , to :: RoleId
  , label :: String
  , pairFacts :: Array PairFactDecl
  }

-- | A relation, and which way it is followed.
type Path =
  { direction :: Direction
  , relation :: RelationId
  }

-- | `set f from p`: for one delivery, the receiver's fact `f` holds the pair
-- | fact `p` of the pair joining receiver and sender.
type Setting =
  { fact :: FactId
  , pair :: PairFactId
  }

-- | A command performed by an instance of `role` becomes `event` on every
-- | instance `path` reaches from it. With `answered`, only when the host's
-- | answer to the command is that event. With `whose` (written `where`), only
-- | along the pairs whose pair fact holds, read when the command is answered:
-- | the same meaning `where` has on a derived fact (version 2).
type Route =
  { role :: RoleId
  , command :: CommandId
  , answered :: Maybe EventId
  , event :: EventId
  , path :: Path
  , whose :: Maybe PairFactId
  , set :: Array Setting
  }

-- | `wakes <event> [when true|false]` on a derived fact (version 2): when the
-- | fact's value at an instance changes (in the direction given, or either),
-- | the event is delivered to that instance. A derived fact otherwise changes
-- | silently, and an instance waiting on it would wait for ever.
type Wake =
  { event :: EventId
  , when :: Maybe Boolean
  }

-- | A truth fact of `role`, computed: whether every / some / none of the
-- | instances `path` reaches (only the pairs whose pair fact `whose` holds,
-- | if given) are in one of `states` (any state, if not given).
type Derived =
  { role :: RoleId
  , fact :: FactId
  , quantifier :: Quantifier
  , path :: Path
  , whose :: Maybe PairFactId
  , states :: Maybe (Array StateId)
  , wake :: Maybe Wake
  }

-- | A refusal tag of `role`'s machine that, on a routed event, means "not
-- | now": the event is held and delivered again when the receiver comes to
-- | rest.
type Holding =
  { role :: RoleId
  , refusal :: RefusalId
  }

type Ensemble =
  { version :: Int
  , id :: String
  , title :: String
  , notes :: Array String
  , roles :: Array RoleDecl
  , relations :: Array RelationDecl
  , routes :: Array Route
  , derived :: Array Derived
  , holding :: Array Holding
  }

-- =============================================================================
-- The ground: what the host supplies
-- =============================================================================

type Instance =
  { id :: InstanceId
  , role :: RoleId
  , config :: Array (Tuple ConfigId Value)
  , facts :: Array (Tuple FactId Value)
  }

type Pair =
  { relation :: RelationId
  , from :: InstanceId
  , to :: InstanceId
  , facts :: Array (Tuple PairFactId Boolean)
  }

-- | Everything the host knows about the instances, at one moment. Read
-- | afresh at every step, so a host that changes a pin between two steps
-- | changes what the next guard reads, as it would with a fact.
type Ground =
  { instances :: Array Instance
  , pairs :: Array Pair
  }

-- | Each role's machine, resolved.
type Machines = Map RoleId Spec

-- | Match each role to the machine it names, by the machine's `id`.
machinesFor :: Ensemble -> Array Spec -> Either (Array String) Machines
machinesFor ensemble specs = case traverse resolve ensemble.roles of
  Just pairs -> Right (Map.fromFoldable pairs)
  Nothing -> Left (map missing (filter (\r -> not (any (\s -> s.id == r.machine) specs)) ensemble.roles))
  where
  resolve r = map (\s -> Tuple r.id s) (find (\s -> s.id == r.machine) specs)
  missing r = "role " <> show r.id <> " names the machine " <> show r.machine <> ", which is not among those given"

roleOf :: Ensemble -> RoleId -> Maybe RoleDecl
roleOf ensemble rid = find (\r -> r.id == rid) ensemble.roles

relationOf :: Ensemble -> RelationId -> Maybe RelationDecl
relationOf ensemble rid = find (\r -> r.id == rid) ensemble.relations

-- | The role a path starts from: the first end followed along, the second
-- | followed against.
sendingRole :: Ensemble -> Path -> Maybe RoleId
sendingRole ensemble path = map end (relationOf ensemble path.relation)
  where
  end r = case path.direction of
    Along -> r.from
    Against -> r.to

-- | The role a path arrives at.
receivingRole :: Ensemble -> Path -> Maybe RoleId
receivingRole ensemble path = map end (relationOf ensemble path.relation)
  where
  end r = case path.direction of
    Along -> r.to
    Against -> r.from

-- | The facts of a role that some route sets for a delivery. They belong to
-- | the ensemble: outside a delivery that sets one, it is false.
deliveryFacts :: Ensemble -> RoleId -> Array FactId
deliveryFacts ensemble role = nub do
  route <- ensemble.routes
  if receivingRole ensemble route.path == Just role then map _.fact route.set else []

-- | The derived facts of a role.
derivedFor :: Ensemble -> RoleId -> Array Derived
derivedFor ensemble role = filter (\d -> d.role == role) ensemble.derived

-- | Does this refusal, from an instance of this role, mean "hold it"?
holdsOn :: Ensemble -> RoleId -> RefusalId -> Boolean
holdsOn ensemble role tag = any (\h -> h.role == role && h.refusal == tag) ensemble.holding
