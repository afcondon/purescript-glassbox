-- | Glassbox.Kinds
-- |
-- | What kind of value each fact holds: declared by the artifact from format
-- | version 3, inferred from the guards before that, and in both cases checked
-- | against how the guards use it.
-- |
-- | Two things need the kind, and both are about saying something of the
-- | machine *without* running it:
-- |
-- |   * the conformance table, which has to choose values for a fact, and for
-- |     a number has to choose the ones on either side of every comparison;
-- |   * a lowering to a logic (`Glassbox.Lower.*`), where a variable has a
-- |     sort.
-- |
-- | ### Declared (version 3)
-- |
-- | Every fact names its kind, and the declaration is the kind. The guards are
-- | then evidence to check it against, never a source of it: a declared
-- | quantity tested bare, or compared with `true`, is a problem. A fact no
-- | guard reads keeps its declared kind, which is the point of declaring it.
-- | Under inference, deleting the only guard that read `target_temp` made it
-- | kindless, and the SMT lowering dropped it from `step`'s arguments; every
-- | obligation written against the old signature then failed to apply
-- | (stage B's B3, 2026-11-28). A machine that declares some facts' kinds and
-- | not others is a problem too: version 3 means every fact.
-- |
-- | ### Inferred (versions 1 and 2)
-- |
-- | Only from evidence in the artifact:
-- |
-- |   * a fact a guard tests bare (`{"fact": "window_open"}`) is a **truth**;
-- |   * a fact compared with a literal, or with a config setting, has that
-- |     literal's or that setting's kind;
-- |   * two facts compared with each other have the same kind;
-- |   * a fact a deadline counts by is a **quantity**;
-- |   * a fact that is only ever *ordered* against other facts (`reading <
-- |     low_setpoint`, with no literal anywhere) is a **quantity**. The
-- |     interpreter would order two strings as well, so this last rule is a
-- |     reading of the artifact and not a consequence of it; it is the one
-- |     place the inference chooses, and one reason version 3 declares.
-- |
-- | Evidence that disagrees, and a fact that is read with nothing to say what
-- | it holds, are `problems`: reported, never resolved by picking one.
module Glassbox.Kinds
  ( module Exports
  , kindOfValue
  , Kinds
  , factKinds
  , configKind
  ) where

import Prelude

import Data.Array (any, concatMap, filter, find, foldl, mapMaybe, nub)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple (Tuple(..))
import Glassbox.Spec (Kind(..), kindName) as Exports
import Glassbox.Spec (CmpOp(..), ConfigId, Expr(..), FactId(..), Guard(..), Kind(..), Spec, Value(..), kindName)

kindOfValue :: Value -> Kind
kindOfValue = case _ of
  VBoolean _ -> Truth
  VNumber _ -> Quantity
  VString _ -> Text

-- | A config setting's kind is its default's.
configKind :: Spec -> ConfigId -> Maybe Kind
configKind spec cid = map (kindOfValue <<< _.default) (find (\c -> c.id == cid) spec.config)

type Kinds =
  { facts :: Map FactId Kind
  , problems :: Array String
  }

-- | One thing a guard or a deadline says about a fact.
data Evidence
  = IsA FactId Kind
  | Same FactId FactId
  | Ordered FactId
  | Read FactId

factKinds :: Spec -> Kinds
factKinds spec = unread (alike (ordered (alike stated)))
  where
  declared :: Map FactId Kind
  declared = Map.fromFoldable (mapMaybe (\f -> map (Tuple f.id) f.kind) spec.facts)

  -- Version 3 is every fact or none.
  undeclared =
    if any (isJust <<< _.kind) spec.facts then
      map (\f -> "fact " <> unFact f.id <> ": declares no kind, and the other facts do; from format version 3 every fact declares one")
        (filter (isNothing <<< _.kind) spec.facts)
    else []

  unFact (FactId r) = r

  what f k = (if Map.member f declared then "declared a " else "a ") <> kindName k

  evidence = concatMap guardEvidence guards <> concatMap deadlineEvidence spec.deadlines
  guards = mapMaybe _.when (concatMap _.cases spec.rules)

  deadlineEvidence d = case d.after of
    FactOf f -> [ IsA f Quantity ]
    _ -> []

  guardEvidence = case _ of
    Holds (FactOf f) -> [ IsA f Truth ]
    Holds _ -> []
    Not g -> guardEvidence g
    And gs -> concatMap guardEvidence gs
    Or gs -> concatMap guardEvidence gs
    Cmp op left right -> compared left right <> (if ordering op then orderedIn left <> orderedIn right else [])

  ordering = case _ of
    OpEq -> false
    OpNe -> false
    _ -> true

  orderedIn = case _ of
    FactOf f -> [ Ordered f ]
    _ -> []

  compared left right = case left, right of
    FactOf f, FactOf g -> [ Read f, Read g, Same f g ]
    FactOf f, other -> [ Read f ] <> known f other
    other, FactOf f -> [ Read f ] <> known f other
    _, _ -> []

  known f = case _ of
    Lit v -> [ IsA f (kindOfValue v) ]
    ConfigOf c -> case configKind spec c of
      Just k -> [ IsA f k ]
      Nothing -> []
    FactOf _ -> []

  nothing = { facts: declared, problems: undeclared }

  stated = foldl
    ( \acc e -> case e of
        IsA f k -> assign f k acc
        _ -> acc
    )
    nothing
    evidence

  -- Facts compared with each other share a kind. Repeated, because a chain
  -- of comparisons carries a kind one link per pass.
  alike start = foldl (\acc _ -> foldl pass acc evidence) start evidence
    where
    pass acc = case _ of
      Same f g -> case Map.lookup f acc.facts, Map.lookup g acc.facts of
        -- Neither is more at fault than the other, so name both.
        Just k, Just k2 | k /= k2 ->
          acc { problems = nub (acc.problems <> [ "facts " <> unFact f <> " (" <> what f k <> ") and " <> unFact g <> " (" <> what g k2 <> ") are compared with each other" ]) }
        Just k, _ -> assign g k acc
        Nothing, Just k -> assign f k acc
        Nothing, Nothing -> acc
      _ -> acc

  ordered start = foldl
    ( \acc e -> case e of
        Ordered f | not (Map.member f acc.facts) -> assign f Quantity acc
        Ordered f@(FactId r) | Just d <- Map.lookup f declared, d /= Quantity ->
          acc { problems = nub (acc.problems <> [ "fact " <> r <> ": declared a " <> kindName d <> " and ordered; only quantities can be" ]) }
        _ -> acc
    )
    start
    evidence

  unread acc = foldl
    ( \a e -> case e of
        Read f@(FactId raw) | not (Map.member f a.facts) ->
          a { problems = nub (a.problems <> [ "fact " <> raw <> ": it is compared only for equality with other facts, so nothing says what kind of value it holds" ]) }
        _ -> a
    )
    acc
    evidence

  assign f@(FactId raw) k acc = case Map.lookup f acc.facts of
    Nothing -> acc { facts = Map.insert f k acc.facts }
    Just had
      | had == k -> acc
      | Just d <- Map.lookup f declared -> acc
          { problems = nub (acc.problems <> [ "fact " <> raw <> ": declared a " <> kindName d <> " and used as a " <> kindName k ]) }
      | otherwise -> acc
          { problems = nub
              ( acc.problems <>
                  [ "fact " <> raw <> ": used as a " <> kindName (min had k) <> " and as a " <> kindName (max had k) ]
              )
          }
