# Relay format gaps: what needs a decision

*2026-11-30. For Andrew. The Grid Explorer's protection relays
(`grid-explorer-rework/upstream/glassbox-format-gaps.md`) reported six
gaps in the format. Each was checked against the source at `31150a4` and,
where a workaround was proposed, by writing the machine out, linting it and
generating its vectors. Four need no change and are written up in
`modelling-timed-devices.md`. This note is the rest: one gap that is real
and has more than one good answer, and one I think should be refused.
Nothing in the format, the runner or the vectors has been changed.*

## Settings that must not cross (gap 6, with what is left of gap 5)

### The problem

A relay with hysteresis picks up at one setting and drops out at a lower
one. If a user sets them the wrong way round, the machine picks up on one
solve and drops out on the next, indefinitely. The format cannot say
"`dropout-percent` must be below `pickup-percent`", so no lint objects and
`setConfig` accepts the world. The Grid Explorer's review of 30 November
found 136 of 656 runs reachable from its page in that condition, and the
exhibit now refuses the settings in host code (`ConfigOrder`,
`prepareWith`).

### The relay

```json
"config": [
  { "id": "pickup-percent",  "default": 100 },
  { "id": "dropout-percent", "default": 95 } ],
"rules": [
  { "from": "closed", "on": "current-changed", "cases": [
    { "when": { "op": "ge", "left": { "fact": "loading-percent" }, "right": { "config": "pickup-percent" } }, "to": "picked-up" },
    { "stay": true } ] },
  { "from": "picked-up", "on": "current-changed", "cases": [
    { "when": { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "dropout-percent" } }, "to": "closed" },
    { "stay": true } ] } ]
```

Set pickup to 90 and leave dropout at 95. A steady loading of 92 moves
`closed` to `picked-up` on one solve and back on the next.

### What the vectors can and cannot see here

The gap write-up says the vectors hold config only at its defaults, and
offers `loading-percent >= pickup-percent` as the case. That case is
covered. `quantityCandidates` counts config defaults among its constants,
so the fact is tried at 95, 96, 100 and 101, both branches are taken, and
the boundary row is there (checked in the relay's committed vectors). A
rule's answer depends only on the order of the fact and the setting, and
every order is in the table.

Two things are genuinely not seen. First, a rule that reads two settings
only ever has them in their default order. No machine in the corpus has
such a rule (checked over `core/machines`), so this has cost nothing yet.
Second, and more to the point, the chatter above is not a property of any
one step. Each step is right by the artifact, and both runtimes agree on
it. It is a property of a run of two steps under certain settings. The
conformance vectors are about runtimes agreeing on single steps, so no
change to the vectors would catch it. The tools that could are the
lowerings, which can state a property over runs, and those need to be told
which settings to assume.

### The options

The first option is to change nothing in the format and write the machine
so that crossing does no harm. Drop out only when the loading is below
both thresholds:

```json
{ "when": { "all": [
    { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "dropout-percent" } },
    { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "pickup-percent" } } ] },
  "to": "closed" }
```

With the settings in order nothing changes. Crossed, the hysteresis shrinks
to zero instead of turning negative, and the machine cannot oscillate. The
machine is total over its settings. Existing machines and vectors are
untouched; the relay's own vectors would gain the second comparison in the
rows for that rule and change no answer. The cost is that a user's setting
is silently reinterpreted: dropout 97 with pickup 90 behaves as dropout 90.
A relay engineer would rather be told. The host can still refuse, as the
Grid Explorer does.

The second option is an `invariants` section: guards over config only,
such as `{ "op": "lt", "left": { "config": "dropout-percent" }, "right":
{ "config": "pickup-percent" } }`. It would be checked in three places. A
lint refuses an artifact whose defaults break it. A new function, say
`Run.admissible :: Spec -> World -> Array Violation`, lets a host check a
world when settings change; `setConfig` should stay total, because making it
fail changes every host for the sake of a few machines. The lowerings emit
the invariants as assumptions (an `ASSUME` in TLA+, an `assert` in SMT), so
a property like "no oscillation at steady loading" can be stated and
proved. This is a format change: a version 4, because a version 3 reader
would otherwise ignore the section silently, and the canonical text gains a
section. Machines without invariants would keep their canonical text and
hash only if the section is written when present and left out when empty,
the way a fact's kind is (`Glassbox.Canonical.fact`); the `deadlines`
block, by contrast, is always written, with its count. The vectors would change
only if the generator also starts varying the order of two settings, and
then only for rules that read two.

The third option is narrower: declared ranges on single settings, a
minimum and maximum per config. It cannot say "dropout below pickup". It
would have caught the Grid Explorer's other settings bug (review R3, a delay
near 2^31 ms that wrapped on JavaScript and not on Python), and it gives
the generator a domain for each setting. It is simpler to check and to
lower than relations between settings.

Separately from all three, the generator could vary the order of two
settings that one rule reads, filtered by invariants if there are any. That
is not a format change and alters no committed vector today, because no
corpus rule reads two settings. The first machine to do so would be the
relay written in the first option's style.

### Recommendation

Take the first option now; it is documented in `modelling-timed-devices.md`
and needs no change here. Make the generator change when the first machine
with a two-setting rule enters the corpus, since that is a hole in the
table's own terms. Do not add an `invariants` section yet.

My reason for holding back on invariants is that they answer a different
question from the one the relay raised. The relay's problem was a machine
that misbehaves under some settings. The guard fixes the machine. An
invariant leaves the machine undefined outside the region and adds a second
place where its meaning lives, which the format has so far refused on
principle (commands on states, not arrows; kinds declared, not inferred).
The case for invariants is proofs: the lowerings cannot assume anything
about settings, so any property that depends on them is false as stated.
When someone writes such a property against a real machine and the
clamped guard does not make it true, that is the time to add them, and the
proof will say what shape they need. If something must be added sooner,
per-setting ranges have the better ratio of value to cost, and they have a
concrete bug behind them.

## Arithmetic in `after` (gaps 1 and 2): refuse

### The problem

An inverse-time overcurrent relay trips after
`t = TMS × k / ((I/Is)^α − 1)`, and integrates: a current that rises while
the timer runs brings the trip forward. `after` is a literal, a config or a
fact, with no arithmetic, and a deadline is read once on entering its state.
The gap write-up says the host could compute the curve, "but then the
relay's behaviour would live in the host, against Glassbox's rule".

### The relay today

It can be written now, and `modelling-timed-devices.md` does. The host
supplies `trip-remaining-ms` as a quantity fact; the deadline reads it; the
non-dropout case of `picked-up` on `current-changed` is a move to
`picked-up`, which re-arms the deadline with the current value. The host
keeps the integral and resets it on the relay's entry to `closed`. That
machine lints clean, its vectors carry the alarm at each candidate value of
the fact, and re-entry costs nothing because `picked-up` has no entry or
exit commands.

### Why I would refuse the change

The write-up's premise is wrong. Glassbox's claim is about which state
follows which event, which commands are owed and which refusals are given.
The README says outright that it claims nothing about timing. The length of
a timer was never inside the claim, so computing it in the host takes
nothing out. And the integral is memory, which the README's first rule for
designers sends to the host, alongside the elevator's floor and the washing
machine's rinse count.

Adding arithmetic would cost a lot. The vectors' completeness rests on one
argument: a guard compares quantities only with constants and with each
other, so only their order matters, and `quantityCandidates` realises every
order. Arithmetic in expressions breaks that argument, and the table stops
being exhaustive. The lowerings refuse non-whole numbers, and a curve with
α = 0.02 cannot be stated in linear integer arithmetic at all. A power
function is also where JavaScript and Rust are least likely to agree to the
last bit, and the claim has no tolerance in it; the Rust notes already flag
fractional numbers in the canonical form as measured by nothing.

If a curve must one day be in the artifact, the shape that does least
damage is the one `clock` already uses: a closed vocabulary named by the
format (`iec-standard-inverse`, `iec-very-inverse`), with its parameters as
settings, evaluated only for the alarm and never in a guard. That keeps
arithmetic out of `Expr`, out of the vectors' order argument and out of the
lowerings. It still leaves the integral in the host. I would not do even
this until a second device wants a curve.

One thing does follow for the format. The README parks a question for
musical hosts: when the tempo changes while a state is pending, does the
deadline move? The relay suggests an answer that needs no new rule: a
deadline moves only when the artifact says so, with a move to the same
state on the event that changes it. The re-arming is then an arrow on the
diagram rather than a property of the clock. That deserves a look when a
musical host arrives; I have not changed the README's wording.

## Not raised here

Gap 3 (two timers in one state, or a history state) is answered by
splitting the relay into its overcurrent element and its auto-recloser,
which is how protection relays are built; both halves lint clean. It is
not a fourth vote for a history state. Gap 4 (commands without amounts) is
the format's stated design. Both are in `modelling-timed-devices.md`.
