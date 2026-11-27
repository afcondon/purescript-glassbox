-- | Glassbox.Kinds
-- |
-- | What kind of value each fact holds, worked out from how the guards use it.
-- |
-- | A fact declaration is an id and a label; the format does not say whether
-- | `reading` is a number or a truth. The interpreter does not need to be
-- | told, because the host hands it values and a comparison between two kinds
-- | simply reads as false. Two things do need to be told, and both are about
-- | saying something of the machine *without* running it:
-- |
-- |   * the conformance table, which has to choose values for a fact, and for
-- |     a number has to choose the ones on either side of every comparison;
-- |   * a lowering to a logic (`Glassbox.Lower.*`), where a variable has a
-- |     sort.
-- |
-- | So the kind is inferred, and only from evidence in the artifact:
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
-- |     place the inference chooses.
-- |
-- | Evidence that disagrees, and a fact that is read with nothing to say what
-- | it holds, are `problems`: reported, never resolved by picking one.
module Glassbox.Kinds
  ( Kind(..)
  , kindName
  , kindOfValue
  , Kinds
  , factKinds
  , configKind
  ) where

import Prelude

import Data.Array (concatMap, find, foldl, mapMaybe, nub)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Glassbox.Spec (CmpOp(..), ConfigId, Expr(..), FactId(..), Guard(..), Spec, Value(..))

data Kind
  = Truth
  | Quantity
  | Text

derive instance eqKind :: Eq Kind
derive instance ordKind :: Ord Kind

kindName :: Kind -> String
kindName = case _ of
  Truth -> "truth"
  Quantity -> "quantity"
  Text -> "text"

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

  nothing = { facts: Map.empty, problems: [] }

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
        Just k, _ -> assign g k acc
        Nothing, Just k -> assign f k acc
        Nothing, Nothing -> acc
      _ -> acc

  ordered start = foldl
    ( \acc e -> case e of
        Ordered f | not (Map.member f acc.facts) -> assign f Quantity acc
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
      | otherwise -> acc
          { problems = nub
              ( acc.problems <>
                  [ "fact " <> raw <> ": used as a " <> kindName (min had k) <> " and as a " <> kindName (max had k) ]
              )
          }
