# Modelling timed devices

*2026-11-30. Written from the Grid Explorer's protection relays
(`devices/machines/overcurrent-relay.json` and
`under-voltage-shedding.json` in `purescript-hylograph-showcases/grid-explorer-rework`),
whose author listed six things the format could not say. Four of them it
can, or it is right not to. This page is how. The two that need a decision
are in `relay-format-gaps-2026-11.md`.*

Every pattern below was checked the same way: the machine fragment was
written out as a whole artifact, passed through `glassbox-cli lint` (clean)
and `glassbox-cli vectors`, and the vectors were read. None of those
machines is in `core/machines`; they were scratch files.

## The relay

An overcurrent relay watches a line's loading. When the loading reaches the
pick-up setting it starts a timer. If the loading is still high when the
timer runs out, it opens the breaker. After a dead time it closes the
breaker again (a reclose) and starts a reclaim timer. If the fault is gone
when reclaim runs out, the reclose count resets. If the relay has to trip
again before then, and the reclose attempts are used up, it locks out.

As a Glassbox machine that is six states (`closed`, `picked-up`, `tripped`,
`reclosing`, `locked-out`, `taken-out`), one event per solve of the power
flow (`current-changed`), one event per timer, and a deadline on each timed
state:

```json
"clock": "milliseconds",
"deadlines": [
  { "in": "picked-up", "fires": "trip-delay-elapsed", "after": { "config": "trip-delay-ms" } },
  { "in": "tripped",   "fires": "dead-time-elapsed",  "after": { "config": "dead-time-ms" } },
  { "in": "reclosing", "fires": "reclaim-elapsed",    "after": { "config": "reclaim-ms" } } ]
```

That is a definite-time relay, and the format says it directly.

## What a deadline is

Four rules, all in `Glassbox.Run` and `Glassbox.Drive`:

- A state has at most one deadline. The timing lint refuses two.
- `after` is an expression: a literal, a config or a fact. It is read once,
  under the world at the moment the state is entered (`alarmFor`).
- A `Stay` leaves a running deadline alone. A `Move`, including a `Move` to
  the state the machine is already in, cancels it and sets the new state's.
  `Drive.fire` calls `arm` on every move and on no stay.
- When the alarm fires, the host delivers the named event like any other.
  Whether it fires on time is outside the claim: the README says Glassbox
  claims nothing about timing.

The last rule matters most for what follows. The conformance vectors hold
two runtimes to the same *alarm request* on entering a state, and to the
same answer when the event arrives. They hold nothing about the clock.

## A delay that depends on the world

An IEC inverse-time relay trips after `t = TMS × k / ((I/Is)^α − 1)`. The
delay is a function of the current. `after` has no arithmetic, so the
machine cannot compute it.

The host can. It computes the delay and supplies it as a quantity fact, and
the deadline reads the fact:

```json
"facts": [
  { "id": "trip-remaining-ms", "label": "Time left on the curve at the present current", "kind": "quantity" } ],
"deadlines": [
  { "in": "picked-up", "fires": "trip-delay-elapsed", "after": { "fact": "trip-remaining-ms" } } ]
```

This is not the relay's behaviour leaking into the host. The behaviour
Glassbox holds is which state follows which event, which commands are owed,
and which refusals are given. The length of a timer was never part of that.
The format puts the *unit* in the artifact (`clock`) and the *number* where
the author chooses; a host-computed number is one of the choices.

The vectors cover it. For a version 3 machine a quantity fact read by
`after` is enumerated at numbers, so the `alarms` section has a row per
candidate value (11 rows for `picked-up` in the relay above, `after`
equal to the fact each time). A Rust host is held to passing the fact through unchanged.

## A delay that changes while it runs

A real inverse-time relay integrates. If the current rises while the timer
runs, the trip comes sooner. A deadline is read on entry, so a `Stay` on
`current-changed` keeps the old due time.

The rule form that re-reads it is the external self-transition. Write the
non-dropout case of `picked-up` as a move to itself:

```json
{ "from": "picked-up", "on": "current-changed", "cases": [
  { "when": { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "dropout-percent" } }, "to": "closed" },
  { "to": "picked-up" } ] }
```

Every solve while picked up now re-enters `picked-up`, and the driver
re-arms it with `trip-remaining-ms` as it stands. `picked-up` has no entry
or exit commands, so re-entry costs nothing. The vectors record the
`move picked-up` with an empty command list.

The arrow says something true: on every solve, the relay re-decides how
long it has left. That is visible in the diagram, which a hidden
re-resolution rule would not be.

What the machine cannot do is remember how far through the curve it got.
That is an integral over time, which is memory, and the README's rule is
that a machine has no memory beyond its state. The host keeps the
accumulated fraction `∫ dt / t(I)` and supplies `trip-remaining-ms` as
`(1 − fraction) × t(I_now)`. This is the same pattern as the elevator's
floor number and the washing machine's rinse count.

A host that wants this must reset the integral when the relay drops out.
The machine tells it when: give `closed` an entry command such as
`reset-trip-integral`, and the host clears its accumulator there.

## Two timers that overlap

The relay's author wanted the reclaim timer to keep running through a
pick-up that drops out before tripping, so that the count resets only when
reclaim succeeds. In one machine that needs `picked-up` to carry two
deadlines, or to remember that it was entered from `reclosing`. The format
has neither. The README lists the history state as deliberately absent.

Real protection does not build it as one machine either. The overcurrent
element (ANSI 50/51) and the auto-recloser (ANSI 79) are separate functions
in a relay, with a trip signal between them. As two Glassbox machines each
timer has a state of its own:

```
overcurrent-element (51)            auto-recloser (79)
  idle                                ready        entry reset-reclose-count
  picked-up   deadline trip-delay     dead-time    deadline dead-time
  operated    entry trip              reclaim      deadline reclaim
                                                   entry close-breaker, count-reclose-attempt
                                      locked-out   final
```

The recloser's `reclaim` state holds its timer for as long as the recloser
is in it, which is the whole time the element is picking up and dropping
out. Only a `tripped` event moves the recloser out of `reclaim`:

```json
{ "from": "reclaim", "on": "tripped", "cases": [
  { "when": { "op": "lt", "left": { "fact": "reclose-attempts-used" }, "right": { "config": "reclose-attempts" } }, "to": "dead-time" },
  { "to": "locked-out" } ] },
{ "from": "reclaim", "on": "reclaim-elapsed", "cases": [ { "to": "ready" } ] }
```

The host wires the two together. When the element asks for `trip`, the
host opens the breaker and delivers `tripped` to the recloser. When the
recloser asks for `close-breaker`, the host closes it and delivers
`breaker-closed` to the element. Both machines lint clean, and their
vectors (21 and 24 rows) are each machine's own.

Two things to know about this split:

- The wiring is host code. `Drive.fire` feeds a command's answering event
  back into the *same* machine; routing one machine's command to another
  machine's event is not something the driver does. The conformance claim
  covers each machine and not the wiring between them.
- The README's "composition" absence is about two machines sharing a
  resource, said in the format. This is two machines run side by side by a
  host, which needs nothing from the format.

The alternative inside one machine is a second copy of `picked-up`
(`picked-up-after-reclose`) that knows it came from `reclosing`. That is
one bit of history, so it does not grow without bound the way a state per
floor would. It does duplicate every pick-up rule, and it still cannot keep
the reclaim timer running, because entering the copy cancels it. The split
is the better answer.

## Commands with an amount

The under-voltage relay's `shed-load` cannot say how many megawatts. That
is by design (README, "Commands hang off states, not arrows"): the machine
emits an intent and the host resolves the details. The amount belongs to
the bus, and the Grid Explorer keeps it there (`BusDecl.sheddableMw`).
Nothing to add.

## What the vectors cover for a setting

A guard that compares a fact with a config, such as

```json
{ "op": "ge", "left": { "fact": "loading-percent" }, "right": { "config": "pickup-percent" } }
```

is tried with the config at its default and the fact on both sides of it.
`quantityCandidates` counts every config default among the constants, so
`loading-percent` is tried at 95, 96, 100 and 101 among others, and both
branches are taken, including the boundary row. What the rule answers
depends only on the order of the fact and the setting, and every order is
in the table. Moving `pickup-percent` to 90 would move the constants and
realise the same orders. So a fact-against-setting guard is covered at
every setting, not only the default.

What is not covered is the order of two settings against each other. If a
rule reads `dropout-percent` and `pickup-percent`, the table only ever has
them in their default order. That is the subject of the next section, and
of the design note.

## Settings that must not cross

A relay with hysteresis drops out below a lower threshold than it picks up
at. If someone sets the drop-out above the pick-up, the relay picks up on
one solve and drops out on the next, for ever. Nothing in the format says
"`dropout-percent` < `pickup-percent`".

There is a way to write the machine so that crossing the settings is
harmless. Drop out only when the loading is below *both* thresholds:

```json
{ "from": "picked-up", "on": "current-changed", "cases": [
  { "when": { "all": [
      { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "dropout-percent" } },
      { "op": "lt", "left": { "fact": "loading-percent" }, "right": { "config": "pickup-percent" } } ] },
    "to": "closed" },
  { "stay": true } ] }
```

With the settings in order the second test is implied by the first and
changes nothing. With them crossed, the effective drop-out is the pick-up,
so the hysteresis shrinks to zero instead of turning negative, and the relay
cannot chatter. The under-voltage relay is the mirror: drop out at or above
both.

The machine is then total over its settings. A host that wants to *refuse*
crossed settings, as the Grid Explorer does with `ConfigOrder`, still can;
it is now refusing a meaningless setting rather than protecting the machine
from one.

One caveat. The vectors for this rule have the settings at their defaults,
95 and 100, where the second test is never decisive. So the vectors cannot
tell this machine from the one without the second test. Whether they should
is the open question in `relay-format-gaps-2026-11.md`.

## Summary

| The relay wanted | Say it like this |
|---|---|
| a definite-time delay | `after` reads a config |
| an inverse-time curve | the host computes it; `after` reads a quantity fact |
| a delay that tracks the current | a `Move` to the same state re-arms; the host keeps the integral |
| reclaim running through a pick-up | two machines, element and recloser, wired by the host |
| an amount on a command | a fact about the thing commanded, kept by the host |
| hysteresis that cannot cross | drop out below both thresholds |
