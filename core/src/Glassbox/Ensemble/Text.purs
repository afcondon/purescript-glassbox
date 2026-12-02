-- | Glassbox.Ensemble.Text
-- |
-- | The ensemble's canonical text form: printed from an `Ensemble` and read
-- | back to the same value. The JSON (`Glassbox.Ensemble.Codec`) is what the
-- | CLI reads and what a second runtime would agree to; this is what a person
-- | reads.
-- |
-- | ```
-- | # notes, one line each
-- | ensemble  boiler  "One boiler, two circuits"
-- | format    1
-- |
-- | roles
-- |   heating  heating  "The central heating circuit"
-- |
-- | relations
-- |   fired-by  heating -> burner  "The circuit's heat comes from this burner"
-- |     pair  <pair-fact>  "<label>"
-- |
-- | routes
-- |   heating burner-on  ->  demand  along fired-by
-- |   copy push  answered pushed  ->  mainline-moved  along sibling
-- |     set  <fact>  from  <pair-fact>
-- |
-- | derived
-- |   burner  heating-wants  some  against fired-by  in heating, boosting
-- |   package  has-pins-to-move  some  along dependant-of  where pin-must-move
-- |
-- | holding
-- |   package  busy
-- | ```
-- |
-- | **Canonical** means the printer has one way to say each value: sections in
-- | that order, empty ones left out, two spaces between fields, labels always
-- | quoted. `parse (print e) == e` for every ensemble, and printing what was
-- | parsed from printed text gives the same text.
module Glassbox.Ensemble.Text
  ( printText
  , parseText
  ) where

import Prelude

import Data.Array (concatMap, drop, filter, foldl, length, null, snoc, uncons)
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, split, stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Glassbox.Ensemble
  ( Derived
  , Direction(..)
  , Ensemble
  , PairFactId(..)
  , Path
  , Quantifier(..)
  , RelationDecl
  , RelationId(..)
  , RoleId(..)
  , Route
  , directionName
  , ensembleVersion
  , ensembleVersionFor
  , quantifierName
  )
import Glassbox.Spec (CommandId(..), EventId(..), FactId(..), RefusalId(..), StateId(..))

-- =============================================================================
-- Printing
-- =============================================================================

printText :: Ensemble -> String
printText e = joinWith "\n" (notes <> header <> sections) <> "\n"
  where
  notes = map (\n -> if n == "" then "#" else "# " <> n) e.notes
  header =
    [ "ensemble  " <> e.id <> "  " <> quote e.title
    , "format    " <> show (ensembleVersionFor e)
    ]
  sections = concatMap section
    [ { name: "roles", lines: map (\r -> [ "  " <> raw r.id <> "  " <> r.machine <> "  " <> quote r.label ]) e.roles }
    , { name: "relations", lines: map relation e.relations }
    , { name: "routes", lines: map route e.routes }
    , { name: "derived", lines: map derived e.derived }
    , { name: "holding", lines: map (\h -> [ "  " <> raw h.role <> "  " <> rawRefusal h.refusal ]) e.holding }
    ]
  section s = if null s.lines then [] else [ "", s.name ] <> Array.concat s.lines

  relation (r :: RelationDecl) =
    [ "  " <> rawRelation r.id <> "  " <> raw r.from <> " -> " <> raw r.to <> "  " <> quote r.label ]
      <> map (\p -> "    pair  " <> rawPair p.id <> "  " <> quote p.label) r.pairFacts

  route (r :: Route) =
    [ "  " <> raw r.role <> " " <> rawCommand r.command
        <> maybe "" (\a -> "  answered " <> rawEvent a) r.answered
        <> "  ->  " <> rawEvent r.event <> "  " <> path r.path
        <> maybe "" (\w -> "  where " <> rawPair w) r.whose
    ]
      <> map (\s -> "    set  " <> rawFact s.fact <> "  from  " <> rawPair s.pair) r.set

  derived (d :: Derived) =
    [ "  " <> raw d.role <> "  " <> rawFact d.fact <> "  " <> quantifierName d.quantifier <> "  " <> path d.path
        <> maybe "" (\w -> "  where " <> rawPair w) d.whose
        <> maybe "" (\ss -> "  in " <> joinWith ", " (map rawState ss)) d.states
        <> maybe "" (\w -> "  wakes " <> rawEvent w.event <> maybe "" (\b -> if b then " when true" else " when false") w.when) d.wake
    ]

  path (p :: Path) = directionName p.direction <> " " <> rawRelation p.relation

-- | A label in double quotes, with `\` and `"` escaped.
quote :: String -> String
quote s = "\"" <> fromCharArray (concatMap escape (toCharArray s)) <> "\""
  where
  escape c = case c of
    '"' -> [ '\\', '"' ]
    '\\' -> [ '\\', '\\' ]
    _ -> [ c ]

-- =============================================================================
-- Parsing
-- =============================================================================

-- | Read the text form. Line-oriented: a section keyword at the margin, its
-- | entries indented by two, an entry's continuation (`pair`, `set`) by four.
parseText :: String -> Either String Ensemble
parseText text = do
  let
    allLines = split (Pattern "\n") text
    noteLines = Array.takeWhile isNote allLines
    rest = drop (length noteLines) allLines
    notes = map noteText noteLines
  numbered <- pure (Array.mapWithIndex (\i l -> { number: i + 1 + length noteLines, text: l }) rest)
  let body = filter (\l -> trim l.text /= "") numbered
  { head: headerLine, tail: afterHeader } <- note "the text is empty" (uncons body)
  Tuple3 id title _ <- parseHeader headerLine
  { head: formatLine, tail: entries } <- note "a `format` line follows the `ensemble` line" (uncons afterHeader)
  version <- parseFormat formatLine
  final <- foldl (\acc l -> acc >>= \st -> line st l) (Right { section: "", e: start id title version notes }) entries
  pure (final.e { version = ensembleVersionFor final.e })
  where
  isNote l = case stripPrefix (Pattern "#") l of
    Just _ -> true
    Nothing -> false
  noteText l = case stripPrefix (Pattern "# ") l of
    Just n -> n
    Nothing -> fromMaybe "" (stripPrefix (Pattern "#") l)

  start id title version notes =
    { version, id, title, notes, roles: [], relations: [], routes: [], derived: [], holding: [] }

  line st l
    | not (indented l.text) =
        if trim l.text `Array.elem` [ "roles", "relations", "routes", "derived", "holding" ] then Right (st { section = trim l.text })
        else failAt l ("expected a section (roles, relations, routes, derived, holding), found " <> trim l.text)
    | otherwise = do
        tokens <- tokenise l
        let continuation = deeper l.text
        e' <- case st.section, continuation of
          "roles", false -> role l tokens st.e
          "relations", false -> relation l tokens st.e
          "relations", true -> pairFact l tokens st.e
          "routes", false -> route l tokens st.e
          "routes", true -> setting l tokens st.e
          "derived", false -> derived l tokens st.e
          "holding", false -> holding l tokens st.e
          "", _ -> failAt l "an entry before any section"
          s, _ -> failAt l ("this line does not belong in " <> s)
        pure (st { e = e' })

  indented t = case stripPrefix (Pattern " ") t of
    Just _ -> true
    Nothing -> false
  deeper t = case stripPrefix (Pattern "    ") t of
    Just _ -> true
    Nothing -> false

  role l tokens e = case tokens of
    [ Word r, Word machine, Quoted label ] -> Right (e { roles = snoc e.roles { id: RoleId r, machine, label } })
    _ -> failAt l "a role is: <role> <machine> \"<label>\""

  relation l tokens e = case tokens of
    [ Word r, Word from, Word "->", Word to, Quoted label ] ->
      Right (e { relations = snoc e.relations { id: RelationId r, from: RoleId from, to: RoleId to, label, pairFacts: [] } })
    _ -> failAt l "a relation is: <relation> <role> -> <role> \"<label>\""

  pairFact l tokens e = case tokens, Array.unsnoc e.relations of
    [ Word "pair", Word p, Quoted label ], Just { init, last: r } ->
      Right (e { relations = snoc init (r { pairFacts = snoc r.pairFacts { id: PairFactId p, label } }) })
    _, _ -> failAt l "a pair fact is: pair <pair-fact> \"<label>\", under a relation"

  route l tokens e = case routeWhere tokens of
    Tuple [ Word r, Word c, Word "->", Word ev, Word dir, Word rel ] whose -> do
      path <- pathOf l dir rel
      Right (e { routes = snoc e.routes { role: RoleId r, command: CommandId c, answered: Nothing, event: EventId ev, path, whose, set: [] } })
    Tuple [ Word r, Word c, Word "answered", Word a, Word "->", Word ev, Word dir, Word rel ] whose -> do
      path <- pathOf l dir rel
      Right (e { routes = snoc e.routes { role: RoleId r, command: CommandId c, answered: Just (EventId a), event: EventId ev, path, whose, set: [] } })
    _ -> failAt l "a route is: <role> <command> [answered <event>] -> <event> along|against <relation> [where <pair-fact>]"

  -- A trailing `where <pair-fact>`, taken off the end.
  routeWhere tokens = case Array.takeEnd 2 tokens of
    [ Word "where", Word p ] -> Tuple (Array.dropEnd 2 tokens) (Just (PairFactId p))
    _ -> Tuple tokens Nothing

  setting l tokens e = case tokens, Array.unsnoc e.routes of
    [ Word "set", Word f, Word "from", Word p ], Just { init, last: r } ->
      Right (e { routes = snoc init (r { set = snoc r.set { fact: FactId f, pair: PairFactId p } }) })
    _, _ -> failAt l "a setting is: set <fact> from <pair-fact>, under a route"

  derived l tokens e = case Array.take 5 tokens, drop 5 tokens of
    [ Word r, Word f, Word q, Word dir, Word rel ], more -> do
      quantifier <- case q of
        "every" -> Right Every
        "some" -> Right Some
        "none" -> Right None
        _ -> failAt l ("a quantifier is every, some or none, not " <> q)
      path <- pathOf l dir rel
      let
        wakesAt = Array.findIndex (case _ of
          Word "wakes" -> true
          _ -> false) more
        before = maybe more (\i -> Array.take i more) wakesAt
        after = maybe [] (\i -> drop (i + 1) more) wakesAt
      { whose, states } <- tail l before
      wake <- case wakesAt of
        Nothing -> Right Nothing
        Just _ -> case after of
          [ Word ev ] -> Right (Just { event: EventId ev, when: Nothing })
          [ Word ev, Word "when", Word "true" ] -> Right (Just { event: EventId ev, when: Just true })
          [ Word ev, Word "when", Word "false" ] -> Right (Just { event: EventId ev, when: Just false })
          _ -> failAt l "wakes is: wakes <event> [when true|false]"
      Right (e { derived = snoc e.derived { role: RoleId r, fact: FactId f, quantifier, path, whose, states, wake } })
    _, _ -> failAt l "a derived fact is: <role> <fact> every|some|none along|against <relation> [where <pair-fact>] [in <state>, ...] [wakes <event> [when true|false]]"

  tail l more = case more of
    [] -> Right { whose: Nothing, states: Nothing }
    _ -> case Array.uncons more of
      Just { head: Word "where", tail: rest } -> case Array.uncons rest of
        Just { head: Word p, tail: rest' } -> do
          t <- tail l rest'
          Right (t { whose = Just (PairFactId p) })
        _ -> failAt l "where names a pair fact"
      Just { head: Word "in", tail: rest } -> do
        names <- traverse word rest
        let states = filter (_ /= "") (map (\n -> fromMaybe n (stripSuffix (Pattern ",") n)) names)
        if null states then failAt l "in names at least one state" else Right { whose: Nothing, states: Just (map StateId states) }
      _ -> failAt l "after the relation: where <pair-fact>, then in <state>, ..."
    where
    word = case _ of
      Word w -> Right w
      Quoted _ -> failAt l "a state is not quoted"

  holding l tokens e = case tokens of
    [ Word r, Word refusal ] -> Right (e { holding = snoc e.holding { role: RoleId r, refusal: RefusalId refusal } })
    _ -> failAt l "a holding is: <role> <refusal>"

  pathOf l dir rel = case dir of
    "along" -> Right { direction: Along, relation: RelationId rel }
    "against" -> Right { direction: Against, relation: RelationId rel }
    _ -> failAt l ("a relation is followed along or against, not " <> dir)

data Tuple3 a b c = Tuple3 a b c

parseHeader :: { number :: Int, text :: String } -> Either String (Tuple3 String String Unit)
parseHeader l = do
  tokens <- tokenise l
  case tokens of
    [ Word "ensemble", Word id, Quoted title ] -> Right (Tuple3 id title unit)
    _ -> failAt l "the first line is: ensemble <id> \"<title>\""

parseFormat :: { number :: Int, text :: String } -> Either String Int
parseFormat l = do
  tokens <- tokenise l
  case tokens of
    [ Word "format", Word n ] -> case Int.fromString n of
      Just v | v <= ensembleVersion -> Right (max 1 v)
      Just v -> failAt l ("format " <> show v <> "; this build reads " <> show ensembleVersion)
      Nothing -> failAt l "format is a number"
    _ -> failAt l "the second line is: format <n>"

data Token = Word String | Quoted String

-- | Split a line into words and quoted labels. Whitespace separates; a label
-- | runs from `"` to the next unescaped `"`.
tokenise :: { number :: Int, text :: String } -> Either String (Array Token)
tokenise l = go [] (toCharArray l.text)
  where
  go acc cs = case uncons cs of
    Nothing -> Right acc
    Just { head: c, tail }
      | c == ' ' || c == '\t' -> go acc tail
      | c == '"' -> do
          { label, rest } <- quoted [] tail
          go (snoc acc (Quoted label)) rest
      | otherwise ->
          let
            w = Array.takeWhile (\x -> x /= ' ' && x /= '\t') cs
          in
            go (snoc acc (Word (fromCharArray w))) (drop (length w) cs)
  quoted acc cs = case uncons cs of
    Nothing -> failAt l "a label is not closed"
    Just { head: '\\', tail } -> case uncons tail of
      Just { head: c, tail: rest } -> quoted (snoc acc c) rest
      Nothing -> failAt l "a label ends in a lone backslash"
    Just { head: '"', tail } -> Right { label: fromCharArray acc, rest: tail }
    Just { head: c, tail } -> quoted (snoc acc c) tail

failAt :: forall a. { number :: Int, text :: String } -> String -> Either String a
failAt l message = Left ("line " <> show l.number <> ": " <> message <> "\n  " <> l.text)

raw :: RoleId -> String
raw (RoleId r) = r

rawRelation :: RelationId -> String
rawRelation (RelationId r) = r

rawPair :: PairFactId -> String
rawPair (PairFactId r) = r

rawCommand :: CommandId -> String
rawCommand (CommandId r) = r

rawEvent :: EventId -> String
rawEvent (EventId r) = r

rawFact :: FactId -> String
rawFact (FactId r) = r

rawState :: StateId -> String
rawState (StateId r) = r

rawRefusal :: RefusalId -> String
rawRefusal (RefusalId r) = r
