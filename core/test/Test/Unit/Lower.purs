-- | Test.Unit.Lower
-- |
-- | Kinds, the quantity rows of the conformance table, and the lowerings.
-- |
-- | What can be tested here is what the lowerings say and refuse. Whether a
-- | lowering *means* what the interpreter means is not a test this package
-- | can run: it takes TLC or a solver to evaluate the lowered text. The table
-- | modules exist so that a host with those tools can, and the many-notations
-- | exhibit does.
module Test.Unit.Lower
  ( lowerUnits
  ) where

import Prelude

import Data.Array (all, any, filter, foldl, length)
import Data.Either (Either(..), isLeft)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (contains, split)
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Glassbox.Conformance (quantityCandidates, suiteFor)
import Glassbox.Kinds (Kind(..), factKinds)
import Glassbox.Lower.SMT (lowerSmt, tableSmt)
import Glassbox.Lower.TLA (lowerTla, tableTla)
import Glassbox.Run (setFact, step, worldFrom)
import Glassbox.Spec (CmpOp(..), Expr(..), FactId(..), Guard(..), Outcome(..), Spec, Value(..))
import Test.Fixture (always, blank, eid, ev, fact, sid, st, stay, to)
import Test.Harness (check, section)

-- | A thermostat with no literal in it anywhere: every comparison is between
-- | two facts, so the kinds have to come from ordering alone.
thermostat :: Spec
thermostat = blank
  { id = "thermostat"
  , initial = sid "idle"
  , states = [ st "idle", st "heating" ]
  , events = [ ev "reading" ]
  , facts = [ fact "reading", fact "low", fact "high", fact "open", fact "spare" ]
  , rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases:
            [ to (Just (And [ Not (Holds (factOf "open")), Cmp OpLt (factOf "reading") (factOf "low") ])) "heating"
            , stay always
            ]
        }
      , { from: sid "heating"
        , on: eid "reading"
        , cases: [ to (Just (Cmp OpGe (factOf "reading") (factOf "high"))) "idle", stay always ]
        }
      ]
  }

factOf :: String -> Expr
factOf = FactOf <<< FactId

-- | The same machine with a threshold that is not whole.
fractional :: Spec
fractional = thermostat
  { rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases: [ to (Just (Cmp OpLt (factOf "reading") (Lit (VNumber 20.5)))) "heating", stay always ]
        }
      ]
  }

-- | A fact used both as a truth and as a quantity.
confused :: Spec
confused = thermostat
  { rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases:
            [ to (Just (And [ Holds (factOf "reading"), Cmp OpLt (factOf "reading") (Lit (VNumber 3.0)) ])) "heating"
            , stay always
            ]
        }
      ]
  }

-- | Constants at 10 and 13, to see what is tried around and between them.
banded :: Spec
banded = thermostat
  { rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases:
            [ to (Just (Cmp OpLt (factOf "reading") (Lit (VNumber 10.0)))) "heating"
            , to (Just (Cmp OpGt (factOf "reading") (Lit (VNumber 13.0)))) "heating"
            , stay always
            ]
        }
      ]
  }

lowerUnits :: Effect (Array Boolean)
lowerUnits = do
  section "Kinds — what a fact holds, read off the guards"
  let kinds = factKinds thermostat
  a <- check "a fact tested bare is a truth"
    (Map.lookup (FactId "open") kinds.facts == Just Truth)
  b <- check "facts only ever ordered against each other are quantities"
    ( all (\f -> Map.lookup (FactId f) kinds.facts == Just Quantity) [ "reading", "low", "high" ]
        && kinds.problems == []
    )
  c <- check "a fact no guard reads has no kind, and that is not a problem"
    (Map.lookup (FactId "spare") kinds.facts == Nothing)
  d <- check "a fact used as two kinds is reported, not resolved"
    (length (factKinds confused).problems == 1)

  section "Conformance — quantities at every value that can change a comparison"
  e <- check "with no constants, as many values as quantities read together"
    (quantityCandidates thermostat 2 == [ 0.0, 1.0 ] && quantityCandidates thermostat 3 == [ 0.0, 1.0, 2.0 ])
  f <- check "around and between constants: below, each constant, the gap, above"
    (quantityCandidates banded 1 == [ 9.0, 10.0, 11.0, 13.0, 14.0 ])
  g <- check "two quantities read together get two values in each gap"
    (quantityCandidates banded 2 == [ 8.0, 9.0, 10.0, 11.0, 12.0, 13.0, 14.0, 15.0 ])
  let suite = suiteFor thermostat
  h <- check "the table takes the branch a comparison guards, and the fall-through"
    ( any (\v -> v.from == sid "idle" && v.outcome == Move (sid "heating")) suite.vectors
        && any (\v -> v.from == sid "idle" && v.outcome == Stay) suite.vectors
        && any (\v -> v.from == sid "heating" && v.outcome == Move (sid "idle")) suite.vectors
        && any (\v -> v.from == sid "heating" && v.outcome == Stay) suite.vectors
    )
  -- idle x reading reads one truth and two quantities: 2 x 2 x 2. heating x
  -- reading reads two quantities: 2 x 2.
  i <- check "a pair is enumerated over what it reads, quantities included"
    (length suite.vectors == 12)
  j <- check "equality at the boundary is a row: reading == high leaves heating"
    ( any
        ( \v -> v.from == sid "heating"
            && v.assignment.facts == [ Tuple (FactId "reading") (VNumber 0.0), Tuple (FactId "high") (VNumber 0.0) ]
            && v.outcome == Move (sid "idle")
        )
        suite.vectors
    )
  k <- check "every row says what step says"
    ( all
        ( \v ->
            let
              world = foldFacts v.assignment.facts (worldFrom thermostat)
              Tuple current record = step thermostat world v.from v.event
            in
              current == v.current && record.outcome == v.outcome
        )
        suite.vectors
    )

  section "Lower — a machine's rules as a formula, or a refusal with reasons"
  let settings = { source: "thermostat.json" }
  l <- check "TLA+: a module named for the machine, first match first"
    ( case lowerTla settings thermostat of
        Right m -> m.name == "ThermostatMachine"
          && contains (Pattern "state = \"idle\" /\\ event = \"reading\" -> IF (~(facts[\"open\"]) /\\ (facts[\"reading\"] < facts[\"low\"])) THEN \"heating\" ELSE state") m.text
          && contains (Pattern "QuantityFacts == {\"reading\", \"low\", \"high\"}") m.text
        Left _ -> false
    )
  m <- check "TLA+: a fact no guard reads is named in the header and nowhere else"
    ( case lowerTla settings thermostat of
        Right found -> length (filter (contains (Pattern "spare")) (lines found.text)) == 1
        Left _ -> false
    )
  n <- check "SMT: one argument per fact read, sorted by kind"
    ( case lowerSmt settings thermostat of
        Right text -> contains (Pattern "(define-fun step ((state State) (event Event) (|fact:reading| Int) (|fact:low| Int) (|fact:high| Int) (|fact:open| Bool)) State") text
          && contains (Pattern "(ite (>= |fact:reading| |fact:high|) |state:idle| state)") text
        Left _ -> false
    )
  o <- check "a number that is not whole is refused by both, with the reason"
    ( refusedFor "not whole" (map (const unit) (lowerTla settings fractional))
        && refusedFor "not whole" (map (const unit) (lowerSmt settings fractional))
    )
  p <- check "a fact used as two kinds is refused by both"
    (isLeft (lowerTla settings confused) && isLeft (lowerSmt settings confused))
  q <- check "the TLA+ table has a row per vector and a configuration to walk it"
    ( case tableTla settings thermostat suite of
        Right t -> t.name == "ThermostatTable"
          && length (filter (contains (Pattern "[state |-> ")) (lines t.text)) == 12
          && t.config /= Nothing
        Left _ -> false
    )
  r <- check "the SMT table has a check per vector"
    ( case tableSmt settings thermostat suite of
        Right text -> length (filter (_ == "(check-sat)") (lines text)) == 12
        Left _ -> false
    )

  pure [ a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r ]
  where
  foldFacts facts world = foldl (\w (Tuple key value) -> setFact key value w) world facts

  refusedFor reason = case _ of
    Left problems -> any (contains (Pattern reason)) problems
    Right _ -> false

  lines = split (Pattern "\n")
