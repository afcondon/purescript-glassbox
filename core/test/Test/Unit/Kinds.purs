-- | Test.Unit.Kinds
-- |
-- | Format version 3: every fact declares its kind, and the guards are checked
-- | against the declaration.
-- |
-- | Corpus first. Each check is a small machine whose answer is a reader's
-- | judgement, and a TRAP names the shortcut that would pass the wrong one:
-- |
-- |   * TRAP signature-from-guards: the lowered signature follows which facts
-- |     the guards read. That is stage B's B3 (2026-11-28): delete the only
-- |     guard reading `target_temp` and `step` loses an argument.
-- |   * TRAP evidence-overrides-declaration: a guard's use silently replaces
-- |     the declared kind instead of being reported against it.
-- |   * TRAP default-a-missing-kind: a version 3 fact with no kind is given
-- |     one instead of the artifact being refused.
-- |   * TRAP hash-drift: declaring kinds is allowed to change the canonical
-- |     text of machines that declare none, so every pinned host refuses an
-- |     unchanged machine.
module Test.Unit.Kinds
  ( kindsUnits
  ) where

import Prelude

import Data.Array (any, filter, length)
import Data.Either (Either(..), isLeft)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (contains, split)
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Glassbox.Export.PureScript (vocabularyModule)
import Glassbox.Host (supplyDeclaredFacts)
import Type.Proxy (Proxy(..))
import Glassbox.Canonical (canonicalBytes)
import Glassbox.Codec.JSON (parseSpec, printSpec)
import Glassbox.DSL.Parse (parseBlocks)
import Glassbox.DSL.Print (Syntax(..), print)
import Glassbox.Kinds (factKinds)
import Glassbox.Lint (lint, rejections)
import Glassbox.Lower.SMT (lowerSmt)
import Glassbox.Lower.TLA (lowerTla)
import Glassbox.Spec (CmpOp(..), ConfigId(..), Expr(..), FactDecl, FactId(..), Guard(..), Kind(..), Spec, Value(..), requiredVersion, versionFor)
import Test.Fixture (always, blank, eid, ev, fact, sid, st, stay, to)
import Test.Harness (check, section)

factOf :: String -> Expr
factOf = FactOf <<< FactId

declared :: String -> Kind -> FactDecl
declared raw k = (fact raw) { kind = Just k }

-- | Heats below `low` with the window shut, stops at `high`. `spare` is read
-- | by no guard at all.
thermostat :: Spec
thermostat = blank
  { id = "thermostat"
  , initial = sid "idle"
  , states = [ st "idle", st "heating" ]
  , events = [ ev "reading" ]
  , facts =
      [ declared "reading" Quantity
      , declared "low" Quantity
      , declared "high" Quantity
      , declared "open" Truth
      , declared "spare" Quantity
      ]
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

-- | B3's break: the only guard that reads `high` deleted.
withoutHigh :: Spec -> Spec
withoutHigh spec = spec
  { rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases:
            [ to (Just (And [ Not (Holds (factOf "open")), Cmp OpLt (factOf "reading") (factOf "low") ])) "heating"
            , stay always
            ]
        }
      , { from: sid "heating", on: eid "reading", cases: [ stay always ] }
      ]
  }

-- | A guard that compares a quantity with a constant far from 0: Havoc's
-- | hand-written 0..2 would never reach it.
withConstant :: Spec -> Spec
withConstant spec = spec
  { rules =
      [ { from: sid "idle"
        , on: eid "reading"
        , cases:
            [ to (Just (And [ Holds (factOf "open"), Cmp OpGt (factOf "reading") (Lit (VNumber 1000.0)) ])) "heating"
            , stay always
            ]
        }
      ]
  }

-- | The same machine read from version 2: nothing declared.
undeclared :: Spec -> Spec
undeclared spec = spec { facts = map (_ { kind = Nothing }) spec.facts }

-- | `idle` alone, with one guard; the facts as given.
oneGuard :: Array FactDecl -> Guard -> Spec
oneGuard facts g = blank
  { id = "one-guard"
  , initial = sid "idle"
  , states = [ st "idle", st "heating" ]
  , events = [ ev "reading" ]
  , facts = facts
  , rules = [ { from: sid "idle", on: eid "reading", cases: [ to (Just g) "heating", stay always ] } ]
  }

parameterLine :: String -> Maybe String
parameterLine text = case filter (contains (Pattern "(define-fun step (")) (lines text) of
  [ l ] -> Just l
  _ -> Nothing
  where
  lines = split (Pattern "\n")

kindsUnits :: Effect (Array Boolean)
kindsUnits = do
  let settings = { source: "thermostat.json" }

  section "Kinds v3 — the signature is the declaration's (TRAP signature-from-guards)"
  a <- check "SMT: deleting the only guard on `high` leaves step's arguments exactly as they were"
    ( case lowerSmt settings thermostat, lowerSmt settings (withoutHigh thermostat) of
        Right before, Right after -> parameterLine before /= Nothing && parameterLine before == parameterLine after
        _, _ -> false
    )
  b <- check "SMT: a fact no guard reads is an argument, with its declared sort"
    ( case lowerSmt settings (withoutHigh thermostat) of
        Right text -> contains (Pattern "(|fact:high| Int) (|fact:open| Bool) (|fact:spare| Int)) State") text
        Left _ -> false
    )
  c <- check "TLA+: so is it a quantity fact, guard or no guard"
    ( case lowerTla settings (withoutHigh thermostat) of
        Right m -> contains (Pattern "QuantityFacts == {\"reading\", \"low\", \"high\", \"spare\"}") m.text
        Left _ -> false
    )
  d <- check "control: undeclared (version 2), the same deletion does change the signature"
    ( case lowerSmt settings (undeclared thermostat), lowerSmt settings (undeclared (withoutHigh thermostat)) of
        Right before, Right after -> parameterLine before /= parameterLine after
        _, _ -> false
    )
  e <- check "a config setting no guard reads is an argument too"
    ( case lowerSmt settings (thermostat { config = [ { id: cfg "margin", label: "margin", default: VNumber 2.0 } ] }) of
        Right text -> contains (Pattern "(event Event) (|config:margin| Int) (|fact:reading| Int)") text
        Left _ -> false
    )
  e2 <- check "and so a config default that is not whole is refused, read or not"
    (isLeft (lowerSmt settings (thermostat { config = [ { id: cfg "margin", label: "margin", default: VNumber 2.5 } ] })))

  e3 <- check "TLA+: QuantityValues realises every order of the quantity facts, and widens with a constant"
    ( case lowerTla settings thermostat, lowerTla settings (withConstant thermostat) of
        Right plain, Right wide ->
          contains (Pattern "QuantityValues == {0, 1, 2, 3}") plain.text
            && contains (Pattern "QuantityValues == {996, 997, 998, 999, 1000, 1001, 1002, 1003, 1004}") wide.text
        _, _ -> false
    )

  section "Kinds v3 — the guards are checked against the declaration (TRAP evidence-overrides-declaration)"
  let
    bareQuantity = oneGuard [ declared "reading" Quantity ] (Holds (factOf "reading"))
    truthVsNumber = oneGuard [ declared "open" Truth ] (Cmp OpEq (factOf "open") (Lit (VNumber 1.0)))
    orderedTruth = oneGuard [ declared "open" Truth, declared "reading" Quantity ] (Cmp OpLt (factOf "open") (factOf "reading"))
    orderedText = oneGuard [ declared "name" Text, declared "other" Text ] (Cmp OpLt (factOf "name") (factOf "other"))
    textEquality = oneGuard [ declared "mode" Text, declared "wanted" Text ] (Cmp OpEq (factOf "mode") (factOf "wanted"))
  f <- check "a declared quantity tested bare is a problem, and the kind stays the declaration's"
    ( let k = factKinds bareQuantity
      in length k.problems == 1 && Map.lookup (FactId "reading") k.facts == Just Quantity
    )
  g <- check "a declared truth compared with a number is a problem"
    (length (factKinds truthVsNumber).problems == 1)
  h <- check "a declared truth ordered against a quantity is a problem"
    (any (contains (Pattern "declared a truth")) (factKinds orderedTruth).problems)
  i <- check "declared text ordered is a problem"
    (any (contains (Pattern "ordered; only quantities")) (factKinds orderedText).problems)
  j <- check "the kinds lint rejects each of them at load"
    (all (\s -> any (\x -> x.lint == "kinds") (rejections (lint s))) [ bareQuantity, truthVsNumber, orderedTruth, orderedText ])
  k <- check "and the lowerings refuse them"
    (all (\s -> isLeft (lowerSmt settings s) && isLeft (lowerTla settings s)) [ bareQuantity, truthVsNumber, orderedTruth ])
  l <- check "two facts compared only for equality: undeclared, nothing says what they hold; declared text, they lower"
    ( length (factKinds (undeclared textEquality)).problems == 2
        && (factKinds textEquality).problems == []
        && case lowerSmt settings textEquality of
          Right text -> contains (Pattern "(|fact:mode| String) (|fact:wanted| String)") text
          Left _ -> false
    )
  m <- check "the thermostat as declared has no problems and no kinds finding"
    ((factKinds thermostat).problems == [] && not (any (\x -> x.lint == "kinds") (lint thermostat)))
  n <- check "a version 2 machine gets no kinds finding, whatever its guards do"
    (not (any (\x -> x.lint == "kinds") (lint (undeclared bareQuantity))))

  section "Kinds v3 — every fact or none (TRAP default-a-missing-kind)"
  let mixed = thermostat { facts = [ declared "reading" Quantity, fact "low", declared "high" Quantity, declared "open" Truth, declared "spare" Quantity ] }
  o <- check "a machine declaring some kinds and not others is a problem, rejected by lint"
    ( any (contains (Pattern "fact low: declares no kind")) (factKinds mixed).problems
        && any (\x -> x.lint == "kinds") (rejections (lint mixed))
    )
  p <- check "declaring kinds makes a machine version 3; declaring none leaves it where it was"
    (requiredVersion thermostat == 3 && requiredVersion (undeclared thermostat) == 1)
  q <- check "JSON: a version 3 artifact with every kind decodes, kinds intact"
    ( case parseSpec v3Json of
        Right s -> s.version == 3 && map _.kind s.facts == [ Just Quantity, Just Truth ]
        Left _ -> false
    )
  r <- check "JSON: a version 3 artifact with one fact missing its kind is refused, naming the fact"
    ( case parseSpec v3MissingJson of
        Left err -> contains (Pattern "open") err
        Right _ -> false
    )
  s <- check "JSON: a file that says 3 and declares no kinds is refused"
    (isLeft (parseSpec v3NoneJson))
  t <- check "JSON: a file that says 2 and declares every kind is read as the 3 it is"
    ( case parseSpec v2ButKindsJson of
        Right spec -> spec.version == 3
        Left _ -> false
    )
  u <- check "JSON: a kind that is not truth, quantity or text is refused"
    (isLeft (parseSpec v3BadKindJson))
  v <- check "JSON: kinds survive a round trip"
    ( let spec = thermostat { version = versionFor thermostat }
      in case parseSpec (printSpec spec) of
        Right back -> back == spec
        Left _ -> false
    )
  w <- check "DSL: kinds survive a round trip through the blocks notation"
    ( case parseBlocks (print Blocks thermostat) of
        Right back -> map _.kind back.facts == map _.kind thermostat.facts
        Left _ -> false
    )
  x <- check "DSL: a version 2 machine prints no kinds and reads back without any"
    ( case parseBlocks (print Blocks (undeclared thermostat)) of
        Right back -> map _.kind back.facts == map (const Nothing) thermostat.facts
        Left _ -> false
    )

  section "Kinds v3 — the canonical text (TRAP hash-drift)"
  y <- check "a machine that declares no kinds has the fact lines it always had"
    (contains (Pattern "\n  fact \"reading\" \"reading\"\n  fact \"spare\" \"spare\"\n") (canonicalBytes (undeclared thermostat)))
  z <- check "a declared kind is in the canonical text, so declaring one changes the hash"
    ( contains (Pattern "fact \"reading\" \"reading\" quantity") (canonicalBytes thermostat)
        && canonicalBytes thermostat /= canonicalBytes (undeclared thermostat)
    )

  section "Kinds v3 — the host is held to the declaration"
  let
    vocabulary = { modulePrefix: "Generated", sourcePath: "thermostat.json", regenerateWith: "make" }
    typedModule = snd (vocabularyModule vocabulary thermostat)
  h1 <- check "the vocabulary module types each fact by its kind, a quantity at the host's choice of q"
    ( contains (Pattern "type FactValues q =\n  ( \"high\" :: q\n  , \"low\" :: q\n  , \"open\" :: Boolean\n  , \"reading\" :: q\n  , \"spare\" :: q\n  )") typedModule
        && contains (Pattern "  , FactValues\n") typedModule
    )
  h2 <- check "a version 2 machine's module has no FactValues"
    (not (contains (Pattern "FactValues") (snd (vocabularyModule vocabulary (undeclared thermostat)))))
  h3 <- check "supplyDeclaredFacts reads a host record of the declared types, ignoring the fields it does not name"
    ( supplyDeclaredFacts (Proxy :: Proxy (ThermostatValues Int)) { reading: 195, low: 190, high: 210, open: false, spare: 0, extra: "unread" }
        == Map.fromFoldable
          [ Tuple (FactId "reading") (VNumber 195.0)
          , Tuple (FactId "low") (VNumber 190.0)
          , Tuple (FactId "high") (VNumber 210.0)
          , Tuple (FactId "open") (VBoolean false)
          , Tuple (FactId "spare") (VNumber 0.0)
          ]
    )
  h4 <- check "two compared facts of different kinds are both named, neither blamed"
    ( any (contains (Pattern "facts open (declared a truth) and reading (declared a quantity) are compared with each other"))
        (factKinds (oneGuard [ declared "open" Truth, declared "reading" Quantity ] (Cmp OpEq (factOf "open") (factOf "reading")))).problems
    )

  pure [ h1, h2, h3, h4, a, b, c, d, e, e2, e3, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z ]
  where
  all pred xs = length (filter pred xs) == length xs
  cfg = ConfigId

-- | What the vocabulary module emits for `thermostat`, written out here
-- | because the test cannot import a generated module. h1 pins the generated
-- | text to the same row.
type ThermostatValues q =
  ( reading :: q
  , low :: q
  , high :: q
  , open :: Boolean
  , spare :: q
  )

v3Json :: String
v3Json = """{"glassbox":3,"id":"m","initial":"a","states":[{"id":"a"}],"facts":[{"id":"reading","kind":"quantity"},{"id":"open","kind":"truth"}]}"""

v3MissingJson :: String
v3MissingJson = """{"glassbox":3,"id":"m","initial":"a","states":[{"id":"a"}],"facts":[{"id":"reading","kind":"quantity"},{"id":"open"}]}"""

v3NoneJson :: String
v3NoneJson = """{"glassbox":3,"id":"m","initial":"a","states":[{"id":"a"}],"facts":[{"id":"reading"}]}"""

v2ButKindsJson :: String
v2ButKindsJson = """{"glassbox":2,"id":"m","initial":"a","states":[{"id":"a"}],"facts":[{"id":"reading","kind":"quantity"}]}"""

v3BadKindJson :: String
v3BadKindJson = """{"glassbox":3,"id":"m","initial":"a","states":[{"id":"a"}],"facts":[{"id":"reading","kind":"number"}]}"""
