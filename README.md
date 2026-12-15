# Glassbox

A state machine as a **data artifact** — authored as a file, run at
runtime, drawn from the same value it is running.

**Watch:** [Glassbox, a machine is a file](https://youtu.be/68DQPUth-w4) (YouTube).

```
glassbox        the machine: data model, runtime, codec, edge set, text export
glassbox-draw   the picture: an adapter onto DataViz.Layout.StateMachine
                (its own repository: afcondon/purescript-glassbox-draw)
```

```sh
spago install glassbox
```

This repository is the `glassbox` package at its root, plus programs that
are workspace members and are never published: `cli/` (the printers' IO),
`plate/` (a machine typeset for checking), `film/` (the promotional film's
geometry; it takes `glassbox-draw`), and `probe/`. Beside them: the
conformance corpus (`machines/`, `ensembles/`, `conformance/vectors/`) and
the second runtime in Rust (`rust/glassbox-rs`).

## The claim

> Given the same sequence of input events, the artifact reaches the same
> state, emits the same effects in the same order, and refuses with the
> same tag.

Not more than that. It does **not** claim that two applications *behave*
the same — behaviour also depends on what feeds the machine events and
what the host does with them — nor anything about timing. Those two
seams are named, small, and outside the claim.

The claim is a property rather than an intention because it is
checkable: enumerate every (state × event × guard-assignment) the
artifact admits and drive each implementation through all of them.

## The acceptance criterion

> **A new machine requires zero lines of PureScript.**

`machines/car-radio.json` is the witness: no constructor names its
states, nothing was recompiled to add it, and no module here knows what
a car radio is. If that ever stops being true the thesis has failed and
everything else is decoration.

## Why separate packages

The core has no dependency on any drawing library. Two consumers need it
that way: a headless conformance runner comparing two implementations of
the format, and any host on a backend where a layout library is not
available or not wanted. Running a machine and drawing one are different
jobs — which is the whole point, since the same machine is meant to run
under an arbitrary UI.

`glassbox-cli` exists for the same reason one step further out. Every
printer in the core is a **pure function** from a `Spec` to a string;
none of them can write a file, so `effect` and `node-fs` stay out of the
library's manifest. The CLI is where that IO lives, and it is as thin as
reading, parsing, and writing allows:

```sh
spago run -p glassbox-cli -- lint machines [config=value ...]
spago run -p glassbox-cli -- edges machines [config=value ...]
spago run -p glassbox-cli -- render-all machines machines/rendered [config=value ...]
spago run -p glassbox-cli -- vocabulary <machines> <out-dir> <module-prefix> [regen-command]
```

`render-all` dumps every machine in every candidate syntax **and as a
state diagram** (with a config assignment, only the diagram, drawn under it:
`package.deploys=true.mermaid.txt`); the reachability lint tries every
assignment of the boolean config and says which states only some assignment
reaches; `vocabulary` emits each machine's alphabet as a
PureScript module of rows. Both read their input **through the codec**, so
a tool can only describe a machine the runtime would itself accept.

The diagram is written out for a reason worth naming: it had no output
anywhere, so nothing was in a position to disagree with the module whose
whole justification is being a second opinion — and it spent a year
emitting kebab-case identifiers, which are a parse error in the dialect it
targets. A printer nobody can see is a printer nobody checks.

## The modules

| Module | |
|---|---|
| `Glassbox.Spec` | the decoded machine — all data, no functions |
| `Glassbox.Run` | the runtime: a pure function of (world, state, event) |
| `Glassbox.Drive` | the driver: what a host does with that function. Runs in `Monad m` and nothing else |
| `Glassbox.Host` | the half of the seam a compiler can check — rows, reports, and the one place a string becomes a member of one |
| `Glassbox.Edges` | the edge set, derived by resolving every pair under a world |
| `Glassbox.Codec.JSON` | the wire format: one bidirectional codec, versioned |
| `Glassbox.DSL.Print` / `Glassbox.DSL.Parse` | the Blocks authoring syntax, printed and read back. `Table` is a second, read-only rendering |
| `Glassbox.Export.StateDiagram` | one-way text export. Emits Mermaid's dialect because things render it for free; imports nothing and draws nothing |
| `Glassbox.Kinds` | what each fact holds: declared from format version 3, inferred before, and checked against the guards either way |
| `Glassbox.Lower.TLA` / `Glassbox.Lower.SMT` | a machine's rules as TLA+ operators and SMT-LIB definitions, for proving things of the machine that runs; refused with reasons when a logic cannot state it |
| `Glassbox.Lint` | the correctness lints that replace the compiler at the boundary. Rejections gate the boot; warnings do not |
| `Glassbox.Export.PureScript` | one-way export of a machine's **alphabet** — its states and commands as rows — so a host can be exhaustive over them. Emits no transitions, so it cannot disagree with the artifact about behaviour |
| `Glassbox.Ensemble` | the second artifact: roles, relations, routes, derived facts, holding; and the host's ground |
| `Glassbox.Ensemble.Run` | the ensemble's runtime: a pure step over the joint state, with an exact trace |
| `Glassbox.Ensemble.Codec` / `.Text` / `.Lint` / `.Lower.TLA` | its wire form, its text form, its lints and alphabet pin, its lowering |
| `Glassbox.Draw` | *(glassbox-draw)* edges → `DataViz.Layout.StateMachine` |

## Running one: the six answers

`Glassbox.Drive` asks a host six questions and imposes `Monad m` and
nothing else — no `MonadState`, no effect system, no UI:

```purescript
type Wiring m =
  { spec    :: Spec
  , phase   :: m StateId            -- where you keep it
  , move    :: StateId -> m Unit
  , world   :: m World              -- what you can tell it
  , perform :: CommandId -> m (Maybe EventId)
  , refused :: RefusalId -> m Unit
  , fork    :: m Unit -> m Unit     -- how not to block
  , arm     :: Maybe Alarm -> m Unit
  }
```

They are fields rather than constraints because the point of the artifact
is that the *same* machine runs in places that do not resemble each other,
and a driver that only ran under one effect system would concede the
argument at the last step. `Test.Unit.Drive` drives a machine in `State`
with `fork = identity`; that module existing is the proof.

Every command of a step is performed before any answer is fed back, and the
answers then fire in the order the commands were declared: a state with two
answering entry commands runs both, whatever the first answer does.

`perform` answers with an **event, not a result** — completion is an event,
which is what keeps a failure arm in the enumeration where a lint can see
it, instead of in a callback where it can be forgotten. `fork` is what makes
an update optimistic and is visibly the host's choice. `arm` is called on
every state change, so *leaving a state cancels its deadline* is a rule of
the driver rather than something each host has to remember.

## The five vocabularies

Owned by different people, and the distinction is load-bearing.

**States and events** are opaque identifiers owned by the machine's
author; no runtime interprets them. **Config and facts** are the two
halves of the world a guard may read — config is declared by the
artifact and *reshapes* the machine, facts are supplied by the host and
describe the world. **Refusals** are a closed list the artifact
declares, so a refusal carries a tag rather than prose. **Commands** are
a closed list too, and they are the contract with the host: it can read
them at load time and say up front which it cannot honour.

From format version 3 every fact also declares its **kind**: `truth`,
`quantity` or `text`. Before that the kind was inferred from the guards
that read the fact, which made it depend on them. Delete the only guard
reading `target_temp` and it had no kind, so a lowering to SMT left it out
of `step`'s arguments, and every obligation written against the old
signature stopped applying. A declared kind is the fact's kind whatever the
guards do. The guards are checked against it, and the `kinds` lint rejects a
machine whose guards use a fact as something else. The host is held to it too: for a v3 machine the generated vocabulary module carries a `FactValues q` row (`Boolean`, `String`, or the host's choice of quantity type `q`), and `Glassbox.Host.supplyDeclaredFacts` will not compile against a host field of the wrong type. A version 3 artifact
where some fact declares no kind is refused, not defaulted. Version 1 and 2
artifacts read as before, and their canonical text and hashes are unchanged.

Config versus parameter has a mechanical test, not a judgement call:
*does the diagram change when you change it?* That test is also why the
derived edge set enumerates every assignment of the **facts** and takes
config at its declared value: config decides which machine this is, and a
fact is transient. Assuming an unreported fact false instead used to drop
guarded transitions out of the picture entirely. That test is why the derived
edge set enumerates every assignment of the **facts** and takes config at
its declared value: config decides which machine this is, and a fact is
transient. Assuming an unreported fact false instead used to drop guarded
transitions out of the picture entirely.

## The rule a designer has to know

**A machine has no memory beyond the state it is in.** Every count,
index, position and history lives in the host and arrives as a fact.
Three machines in the corpus forced this independently — the elevator's
floor number, the washing machine's rinse count, and pause/resume, which
wants a history state the format cannot express. Nothing in the format
tells an author this, and each has an obvious wrong answer the format
accepts without complaint: a state per floor, a state per rinse, a
paused-state per step.

## Commands hang off states, not arrows

A machine drives something as well as describing it, and the commands
belong to a **state**, on entry and on exit:

```
recording:
  entry  start-recorder
  exit   stop-recorder
  record, play  -> playing
  stop          -> stopped
```

*Entering Recording starts the recorder* is written once and holds for
every inbound edge, including the one somebody adds next month. Under
the rejected shape — a command on each arrow — the fifth edge is the one
that forgets, with the compiler perfectly happy.

Three rules, each a decision rather than a consequence:

- **A refusal commands nothing.** A refused press that nonetheless does
  something is the bug the `Stay`/`Refuse` distinction exists to expose.
- **`Stay` commands nothing** — it is a statechart *internal*
  transition, so nothing is exited and nothing entered.
- **`Move` to the state you are already in exits and re-enters.** That
  is the *external* self-transition, and re-entering Recording genuinely
  restarts the recorder. Statecharts need an explicit annotation for
  this; the format gets it free from a field it has for other reasons.

Commands carry no arguments. The machine emits an intent and the host,
which holds all the memory, resolves the details.

**Prefer `entry`; reach for `exit` rarely.** The corpus taught this and
it was not predicted. An entry command says *what must now be true*, so
it is safe however you arrived; an exit command is only safe when no
neighbouring state could want the thing kept. The elevator's obvious
`doors-open exit close-doors` is wrong, because `doors-held` is next
door. The washing machine has twelve states, no exit commands, and reads
better for it.

## What is deliberately absent

**Edge-specific commands.** A command that depends on *which event you
arrived by* cannot be said. Shipping both shapes at once is how a format
becomes unreadable; this one waits for an application that needs it.

**Composition, inside a machine.** A machine is still one flat machine:
it cannot contain another, and it cannot be two at once.

What used to be listed here, two machines sharing a resource, now exists
**beside** the machine format rather than in it: see "Ensembles" below. The
boiler that was the example (heating and hot water sharing one burner) is
`ensembles/boiler.ensemble`, over the corpus's unchanged `heating.json`
and two new machines, in zero lines of PureScript. What composition still
does not give, tried and written up in
`docs/kb/plans/glassbox-open-forks.md` ("Composition: three claims on the
format"):

- **A product whose components depend on each other.** Two machines joined
  by a relation read well, and run wrong when one's entry command should wait
  for the other's state (the portfolio's copy: dirty and behind).
- **Seat-time decisions over neighbours.** An instance that decides its state
  from a neighbour's, at seating, reads a neighbour that may not have decided
  yet. There is no seating order in the ensemble.
- **Arguments on commands** are still absent, and need not be: the
  ensemble's trace names the delivery and the instances a guard ranged over,
  which is what a host resolving `move-pin` or `reconcile` wants.

**A history state.** A machine has no memory, so a state cannot return
whence it came. Three independent machines have now wanted it — the
looper's pause/resume, and Bosun's `reloading`, which cannot know whether
it was entered from `held` or `raised`. Each time the honest workaround
has been to narrow the machine rather than widen the format, and each time
that has been defensible; it will not always be.

## Ensembles: machines that talk

An **ensemble** is a second kind of file, `<id>.ensemble` (text) or
`<id>.ensemble.json` (wire). It says how instances of machines are joined
and never what any machine does. Written for the portfolio tool, whose two
machines run as hundreds of instances; the plan is
`docs/kb/plans/glassbox-composition.md`, and its "Design, as built" section
is the reference.

```
ensemble  boiler  "One boiler: heating and hot water sharing a burner"
format    1

roles
  burner  burner  "The burner both circuits share"
  heating  heating  "The central heating circuit"
  hot-water  hot-water  "The hot water circuit"

relations
  fired-by  heating -> burner  "The heating circuit's heat comes from this burner"
  water-fired-by  hot-water -> burner  "The cylinder's heat comes from this burner"

routes
  heating burner-on  ->  demand  along fired-by
  heating burner-off  ->  release  along fired-by
  ...

derived
  burner  heating-wants  some  against fired-by  in heating, boosting
  burner  water-wants  some  against water-fired-by  in reheating
```

- **Roles** name machines. **Relations** are directed between roles and may
  declare **pair facts**; the host supplies the instances and the pairs, as
  it supplies facts.
- **Routes**: a command performed by one instance becomes an event on the
  instances a relation reaches (`along` or `against` it), optionally only
  when the host answered it with a given event, and may set **delivery
  facts** on the receiver from the pair.
- **Derived facts**: a truth fact computed as `every`, `some` or `none` of
  the related instances being in a set of states.
- **`where` on a route** (format 2): `copy push answered pushed ->
  source-changed along copy-of where touches` follows only the pairs whose
  pair fact holds, read when the command is answered; the same meaning
  `where` has on a derived fact.
- **Wakes** (format 2): `derived package upstreams-in-flight some along
  upstream-of where can-change in ... wakes upstreams-settled when false`
  delivers the event to an instance when the fact's value there changes (in
  the direction named). Checked after every step, instances by id, facts in
  file order, with the step's cause; without it a derived fact changes
  silently and an instance waiting on it waits for ever.
- **Injected events may carry delivery facts**: `injectWith` in the
  runtime, `"set": {"change-touches-it": true}` on a population's `script`
  entry. Only delivery facts (those some route sets); `checkInjection` and
  `checkScript` refuse anything else, which is a host fact.
- **Holding**: refusal tags that mean "not now": the event is held and
  delivered again when the receiver comes to rest. That is how the format
  stayed unchanged: a machine says `refuse busy`, and the ensemble says that
  `busy` is held. There is no `defer` outcome.

`Glassbox.Ensemble.Run` is a pure step over the joint state, stepping each
instance with `Glassbox.Run.step` unmodified. Its order is fixed by a stated
rule (role order then instance id; one FIFO queue; answers, then routes in
file order, receivers by id), so the host's listing order decides nothing,
and its trace cites, for every derived fact a guard read, the delivery that
brought each instance into the membership that mattered. `settleWatching`
stops a run whose joint state repeats and names the lines, instances and
commands of the cycle, where `settle` would burn its fuel; the CLI's
`ensemble run` uses it.

An ensemble that uses neither `where` on a route nor a wake is written as
format 1, and every format 1 file reads as before; one that uses either is
format 2, and a file that says 1 and uses them is read as the 2 it is. **The claim,
extended:** given the same instances, pairs and input events, an ensemble
reaches the same joint state and emits the same commands in the same order.

`Glassbox.Ensemble.Lower.TLA` lowers an ensemble over a finite population to
one TLA+ module over the machines' own lowerings, with the population's dry
host, performing commands in **any** order so that what TLC proves holds for
every order the host's commands might finish in.

```sh
spago run -p glassbox-cli -- ensemble lint  ensembles/boiler.ensemble machines
spago run -p glassbox-cli -- ensemble run   ensembles/boiler.ensemble machines ensembles/boiler.population.json --events
spago run -p glassbox-cli -- ensemble lower tla ensembles/boiler.ensemble machines ensembles/boiler.population.json <out>
spago run -p glassbox-cli -- ensemble text|json <ensemble>
```

The Rust runtime runs machines, not ensembles.

## Three surfaces, one value

**Blocks** is what a person edits, **JSON** is what hashes and what a
second runtime agrees to, and **Table** and **state-diagram text** are
read-only renderings. All decode to or derive from the same `Spec`,
which is the only reason it is safe to have more than one.

Blocks round-trips a machine's *meaning* rather than its byte layout:
`parse (print s)` behaves identically to `s` on the full (state × event)
cross product and carries the same declarations, prose and deadlines,
but need not recover `s.rules` in the same array order, because the
printer groups events that share a case list. What holds instead, and is
what matters for a file in git, is that printing is **idempotent through
a parse** — an author's file is stable once written.

## Timing

`after` is a bare quantity, and the machine declares the **clock** it is
counted in — `milliseconds`, `seconds`, `minutes`, `beats`, `frames`.
Before that existed, the only record of what the number meant was the
spelling of a config key (`boost-minutes`, `count-in-beats`), and the
corpus was already running three units across four machines on that basis.
The timing lint refuses a machine with deadlines and no clock, and refuses
two deadlines on one state — the runtime runs the first and the printer
prints them all.

`millisecondsPer` converts the three wall-clock units and answers `Nothing`
for `beats` and `frames`, which is the honest answer: a beat is not a
duration until somebody says what the tempo is. The question parked behind
that `Nothing` — when the tempo changes while a state is pending, does the
deadline move? — is deliberately open until a musical host needs it.

## Two runtimes

`rust/glassbox-rs` is the same format in Rust — `spec`, `codec`, `run`,
`drive`, `canonical`, transcribed decision for decision — for a host that
cannot run JavaScript; the looper daemon is the first. It is held to this
runtime by data: `make vectors` writes every (state × event ×
guard-assignment) of every machine and what `Glassbox.Run.step` answers to
`conformance/vectors/`, and `cargo test` there replays the lot. Schema in
`conformance/README.md`; the story, the numbers and the open questions in
`docs/rust-runtime.md`.

## Tests

```sh
spago test
```

Drives the five-machine corpus in `machines/`: round-trip equality
on the full (state × event) cross product, behaviour parity with the
PureScript machine this replaced, config genuinely reshaping the derived
edge set, every arrival at a state running that state's entry commands
whichever edge it came along, and the boundary refusing a future
version, a malformed case and non-JSON.

Plan: `docs/kb/plans/the-same-machine.md` in the afc-work docs repo.
