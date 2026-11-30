# The conformance table tried quantities as booleans

*Found 2026-11-27 while building stage B of the many-notations exhibit
(`docs/kb/plans/many-notations-stage-b-results.md` in the docs repo).
Changed in `bf8c944`. An earlier version of this note, and of that commit's
message, said the table "never took the branch" of a comparison between
facts. That was wrong, and what is below is what the old table did, checked
by generating it from `0007bc4`.*

## The claim the table carries

The README states Glassbox's claim as a property: given the same events, two
runtimes reach the same state, emit the same commands and refuse with the
same tag, and it calls that checkable because one can enumerate every
(state × event × guard-assignment) a machine admits. `Glassbox.Conformance`
is that enumeration, and `conformance/vectors/` is what the Rust runtime
replays.

## What it enumerated

For config, the right thing: the declared default, the negation of a
boolean, and every literal a guard compares the setting against.

For facts, `false` and `true`. Every fact, whatever it held.

So for a guard that orders two facts,

    { "op": "ge", "left": { "fact": "reading" }, "right": { "fact": "target_temp" } }

the rows were the four pairs of booleans. `Glassbox.Run.compareValues`
orders two booleans (`false < true`), so those four rows do realise less,
equal and greater, and **both branches of the guard were taken, including
the boundary row**. For a comparison between two facts the old table was
order-complete by accident.

What was wrong with it:

1. **No row put a number in a fact.** A runtime that orders numbers through
   different code than it orders booleans, which is most of them, had its
   numeric ordering of facts held to nothing. The Rust runtime is in that
   position.
2. **A fact compared with a numeric literal was dead.** `reading < 20` was
   tried at `reading = false` and `reading = true`; a boolean against a
   number reads as false, so the guarded branch was never taken. No corpus
   machine does this, which is why nothing showed it.
3. **Three quantities read together** need three distinct values to realise
   every order, and booleans have two.
4. **The rows could not be checked against a typed statement of the
   machine.** A solver will not take `false` for an integer.

## What it enumerates now

Facts are enumerated by the kind of value they hold (`Glassbox.Kinds`, read
off the guards: a fact tested bare is a truth, one compared with a literal
has the literal's kind, two compared with each other share a kind, one only
ever ordered is a quantity).

A quantity is tried at every value that can change a comparison and at no
others. A guard can only compare a quantity with a constant or with another
quantity, so what a rule answers depends on nothing but the order of the
quantities among themselves and against the constants.
`Conformance.quantityCandidates` realises every such order over the whole
numbers:

- every constant any guard mentions;
- in each gap between neighbouring constants, and below the least and above
  the greatest, as many whole numbers as there are quantities read together
  by that rule, so they can sit in one gap in any order;
- with no constants, `0 .. n - 1`.

For the exhibit's machine the table has the same 35 rows as before, with
`0` and `1` where it had `false` and `true`. The committed vectors of all
seven corpus machines are unchanged.

## What it is checked by

The exhibit's control B5 changes `OpGe` to `OpGt` in `Glassbox.Run`, writes
the table with the broken interpreter, and has TLC and z3 check it against
the lowerings (`Glassbox.Lower.*`). Both disagree at the boundary row. That
needs the rows to be numbers (item 4); it does not show the old rows would
have missed the same slip in this interpreter, and they would not have.

## Still open, in this repository

1. **No corpus machine compares facts.** So `cargo test` still replays no
   row with a number in a fact, and the Rust runtime's ordering of facts is
   held to nothing. The fix is a corpus machine with a comparison between
   facts; the exhibit's `machines/zone.json` is one. Not done, because a
   corpus machine also lands in `rendered/`, the embeds and the probe.
2. **Whole numbers only.** A machine whose quantities are fractional is tried
   at the whole numbers around its constants, which is not exhaustive for it.
3. **Kinds are inferred, not declared.** A fact declaration is an id and a
   label. The inference has one rule that chooses rather than deduces (a
   fact only ever ordered is taken to be a quantity, though the interpreter
   would order two strings), and a fact no guard reads has no kind at all,
   which is what broke the exhibit's control B3. Declaring a fact's kind in
   the artifact would be a format change (version 3) and would turn
   `Glassbox.Kinds` from an inference into a check. Undecided.
   *Decided since: format version 3 declares every fact's kind (`272b894`).*
4. **Text facts** are tried at every text a guard names and two that none
   does. Ordering between text values is not enumerated.
