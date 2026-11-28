-- | Glassbox.Lower
-- |
-- | What the lowerings share: deciding whether a machine can be stated in a
-- | logic at all, and in what terms.
-- |
-- | A lowering (`Glassbox.Lower.TLA`, `Glassbox.Lower.SMT`) restates an
-- | artifact's rules as a formula, so that something can be **proved of the
-- | machine that runs** rather than of a second copy written beside it. It is
-- | a view generated for checking and for nothing else: no host runs it. That
-- | is the difference from generating a runtime, which `the-same-machine.md`
-- | rejects.
-- |
-- | ### What a lowering states, and what it does not
-- |
-- | It states `resolve`: which outcome a state gives an event under a world,
-- | with cases tried in order and the first match winning. It does not state:
-- |
-- |   * **commands**. They do not affect where the machine goes.
-- |   * **time**. A deadline's event is an ordinary event with an ordinary
-- |     rule, and that rule is lowered; *when* the event arrives is not. A
-- |     proof over the lowering therefore treats a deadline's event as able to
-- |     arrive at any moment, which is more than the host allows, so what is
-- |     proved of safety still holds.
-- |   * **a missing fact**. The interpreter reads a fact the host did not
-- |     supply as false; the lowering has every fact present. The boot check
-- |     (`Glassbox.Host.reportFacts`) is what makes that so.
-- |
-- | Each of those is written into the generated file's header, because a
-- | proof is only as good as the reader's knowledge of what it is a proof of.
-- |
-- | ### What it refuses
-- |
-- | The logics have integers, truths and (for equality only) text. A machine
-- | that needs more is **refused with reasons**, never lowered approximately:
-- |
-- |   * a number that is not whole, in a guard or as a config default;
-- |   * ordering applied to truths or to text;
-- |   * a comparison between two kinds, which the interpreter reads as false
-- |     and which is a mistake in the artifact;
-- |   * a fact whose kind the artifact does not determine (`Glassbox.Kinds`).
-- |
-- | ### Trust
-- |
-- | A lowering is code, and a proof over its output says nothing if it
-- | lowered the machine wrongly. Two lowerings written here share whatever is
-- | wrong here, so they do not check each other. What holds a lowering to the
-- | interpreter is the conformance table (`Glassbox.Conformance`) evaluated
-- | against the lowered text by the logic's own tool: `tableTla` and
-- | `tableSmt` write the table in a form that tool can check.
module Glassbox.Lower
  ( Plan
  , plan
  , wholeNumber
  , exprKind
  , Arm
  , arms
  ) where

import Prelude

import Data.Array (concatMap, filter, mapMaybe, nub, nubByEq, null, takeWhile, uncons)
import Data.Either (Either(..))
import Data.Int (fromNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))
import Glassbox.Export.PureScript (moduleNameFor)
import Glassbox.Kinds (Kind(..), Kinds, configKind, factKinds, kindName, kindOfValue)
import Glassbox.Spec
  ( Case
  , CmpOp(..)
  , ConfigId(..)
  , EventId
  , Expr(..)
  , FactId(..)
  , Guard(..)
  , Outcome
  , Rule
  , Spec
  , StateId
  , Value(..)
  )

-- | A machine a lowering can state.
type Plan =
  { spec :: Spec
  -- | A name fit for a module: `ZoneMachine` for the artifact `zone`.
  , name :: String
  -- | Every fact the artifact declares, in declaration order, with its kind.
  -- | The signature is the declaration's and not the guards', so deleting a
  -- | guard cannot change it. (In a version 1 or 2 machine a fact no guard
  -- | reads has no kind, and is left out with a note saying so.)
  , facts :: Array (Tuple FactId Kind)
  -- | Every config setting, likewise. A setting's kind is its default's.
  , config :: Array (Tuple ConfigId Kind)
  , kinds :: Kinds
  -- | One per (state, event) with a rule, in the order the artifact gives.
  , arms :: Array Arm
  -- | What the reader of the output must know. Goes in the header.
  , notes :: Array String
  }

-- | What one state does with one event: guarded outcomes in order, then the
-- | outcome when no guard holds.
type Arm =
  { from :: StateId
  , on :: EventId
  , guarded :: Array (Tuple Guard Outcome)
  , otherwise :: Maybe Outcome
  }

-- | A whole number, or nothing. The logics count in integers.
wholeNumber :: Number -> Maybe Int
wholeNumber = fromNumber

plan :: Spec -> Either (Array String) Plan
plan spec =
  if null problems then Right
    { spec
    , name: moduleNameFor spec <> "Machine"
    , facts
    , config
    , kinds
    , arms: arms spec
    , notes
    }
  else Left problems
  where
  kinds = factKinds spec
  guards = mapMaybe _.when (concatMap _.cases spec.rules)
  problems = nub (kinds.problems <> concatMap (guardProblems spec kinds) guards <> concatMap fractionalDefault spec.config)

  -- Every setting is an argument, read or not, so its default has to be a
  -- value the logic can state.
  fractionalDefault c = case c.default of
    VNumber n | not (isJust (wholeNumber n)) -> [ "config " <> rawConfig c.id <> ": the default " <> show n <> " is not whole" ]
    _ -> []
  rawConfig (ConfigId raw) = raw

  facts = mapMaybe (\f -> map (Tuple f.id) (Map.lookup f.id kinds.facts)) spec.facts
  config = map (\c -> Tuple c.id (kindOfValue c.default)) spec.config

  unreadFacts = filter (\f -> not (Map.member f.id kinds.facts)) spec.facts

  notes =
    [ "States the machine's rules: which state follows an event, first matching case first."
    , "Commands are not stated; they do not affect where the machine goes."
    , "Every fact is taken to be supplied. The host's boot check is what makes that so."
    , "Quantities are whole numbers."
    ]
      <> (if null spec.deadlines then [] else [ "Deadlines are not stated as time: the event a deadline fires is an ordinary event here and may arrive at any moment." ])
      <> map (\f -> "Fact " <> rawFact f.id <> " is declared but no guard reads it, and it declares no kind (a version 1 or 2 machine), so it does not appear.") unreadFacts

  rawFact (FactId raw) = raw

-- | The rules as a lowering wants them: the first rule for each pair (later
-- | ones are unreachable, as `ruleFor` finds the first), and each rule's cases
-- | cut at the first catch-all.
arms :: Spec -> Array Arm
arms spec = map arm (nubByEq (\a b -> a.from == b.from && a.on == b.on) spec.rules)
  where
  arm :: Rule -> Arm
  arm rule =
    { from: rule.from
    , on: rule.on
    , guarded: mapMaybe (\c -> map (\g -> Tuple g c.outcome) c.when) (takeWhile hasGuard rule.cases)
    , otherwise: map _.outcome (firstCatchAll rule.cases)
    }

  hasGuard :: Case -> Boolean
  hasGuard c = isJust c.when

  firstCatchAll cases = case uncons (filter (not <<< hasGuard) cases) of
    Just { head } -> Just head
    Nothing -> Nothing

-- | The kind of value an expression holds, where the artifact determines it.
exprKind :: Spec -> Kinds -> Expr -> Maybe Kind
exprKind spec kinds = case _ of
  Lit v -> Just (kindOfValue v)
  ConfigOf c -> configKind spec c
  FactOf f -> Map.lookup f kinds.facts

guardProblems :: Spec -> Kinds -> Guard -> Array String
guardProblems spec kinds = case _ of
  Holds e -> case exprKind spec kinds e of
    Just Truth -> []
    Just k -> [ describe e <> " is tested as a condition but holds a " <> kindName k ]
    Nothing -> [ describe e <> " is tested as a condition but nothing says what it holds" ]
  Not g -> guardProblems spec kinds g
  And gs -> concatMap (guardProblems spec kinds) gs
  Or gs -> concatMap (guardProblems spec kinds) gs
  Cmp op left right ->
    whole left <> whole right <> case exprKind spec kinds left, exprKind spec kinds right of
      Just a, Just b
        | a /= b -> [ describe left <> " (a " <> kindName a <> ") is compared with " <> describe right <> " (a " <> kindName b <> ")" ]
        | ordering op && a /= Quantity -> [ describe left <> " and " <> describe right <> " are ordered, and only quantities can be" ]
        | otherwise -> []
      _, _ -> [ describe left <> " is compared with " <> describe right <> " and the kind of one of them is not determined" ]
  where
  ordering = case _ of
    OpEq -> false
    OpNe -> false
    _ -> true

  whole = case _ of
    Lit (VNumber n) | not (isJust (wholeNumber n)) -> [ "the number " <> show n <> " is not whole" ]
    _ -> []

  describe = case _ of
    Lit v -> "the literal " <> show v
    ConfigOf (ConfigId c) -> "config " <> c
    FactOf (FactId f) -> "fact " <> f
