// bench-ensemble-wake.mjs: the cost of an ensemble with a waking derived fact.
//
// A comb of independent library + dependant pairs (each library unreleased,
// each dependant taking it by path: 5 commands a pair), run through the
// portfolio's release ensemble, whose `upstreams-in-flight` wakes its package.
// The population is the shape `portfolio plan --population` writes for such
// a comb, built here so the benchmark needs no snapshot.
//
//   node scripts/bench-ensemble-wake.mjs <machines-dir> [pairs changed of total ...]
//
// <machines-dir> holds release.ensemble, copy.json and package.json (the
// portfolio's machines/). Each argument is `changed/total`: `300/300` is a
// comb of 300 pairs, all changed (ground grows with the run); `300/1000` is
// 300 changed among 1,000 (a fixed ground, the run alone grows). Prints the
// commands, seconds, and how many times a waking fact was evaluated.
// Needs `spago build` first; reads ../output.

import { readFileSync } from "node:fs";

const out = new URL("../output/", import.meta.url).href;
const load = (m) => import(`${out}${m}/index.js`);
const [dir, ...runs] = process.argv.slice(2);
const C = await load("Glassbox.Codec.JSON"), E = await load("Glassbox.Ensemble"), EC = await load("Glassbox.Ensemble.Codec"),
  ET = await load("Glassbox.Ensemble.Text"), R = await load("Glassbox.Ensemble.Run"), M = await load("Data.Maybe"),
  T = await load("Data.Tuple"), S = await load("Data.Set"), O = await load("Data.Ord");

const ensemble = ET.parseText(readFileSync(`${dir}/release.ensemble`, "utf8")).value0;
const machines = E.machinesFor(ensemble)(["copy", "package"].map((n) => C.parseSpec(readFileSync(`${dir}/${n}.json`, "utf8")).value0)).value0;
const answers = { commit: "committed", "fast-forward": "fast-forwarded", reconcile: "reconciled", push: "pushed", build: "built", "move-pin": "pin-moved", publish: "published", "announce-change": "announced", deploy: "deployed" };

function comb(changed, total) {
  const instances = [], pairs = [];
  const copyFacts = { "snapshot-is-old": false, "mainline-has-work-not-here": false };
  for (let k = 0; k < total; k++) {
    const n = String(k).padStart(4, "0"), lib = `lib${n}`, dep = `dep${n}`;
    instances.push({ id: dep, role: "package", config: { publishes: false, deploys: false }, facts: {}, seat: "released" });
    instances.push({ id: lib, role: "package", config: { publishes: true, deploys: false }, facts: {}, seat: k < changed ? "unreleased" : "released" });
    instances.push({ id: `${dep}@mbp`, role: "copy", facts: copyFacts, seat: "in-step" });
    instances.push({ id: `${lib}@mbp`, role: "copy", facts: copyFacts, seat: "in-step" });
    pairs.push({ relation: "copy-of", from: `${dep}@mbp`, to: dep, facts: { touches: false } });
    pairs.push({ relation: "copy-of", from: `${lib}@mbp`, to: lib, facts: { touches: false } });
    pairs.push({ relation: "dependant-of", from: dep, to: lib, facts: { "pin-must-move": false, "admits-new-version": false, "by-path": true, "reached-another-way": false } });
    pairs.push({ relation: "upstream-of", from: dep, to: lib, facts: { "can-change": true } });
  }
  return EC.parsePopulation(JSON.stringify({ instances, pairs, answers })).value0;
}

const ordT = T.ordTuple(O.ordString)(O.ordString);
for (const run of runs) {
  const [changed, total] = run.split("/").map(Number);
  const population = comb(changed, total);
  const seats = population.instances.map((i) => T.Tuple.create(i.id)(i.seat.value0));
  const groundOf = (h) => EC.groundAfter(population)(h);
  const perform = (h) => (line) => {
    const a = answers[line.command];
    return T.Tuple.create(S.insert(ordT)(T.Tuple.create(line.instance)(line.command))(h))(a ? M.Just.create(a) : M.Nothing.value);
  };
  const t0 = performance.now();
  const result = R.settle(ensemble)(machines)(groundOf)(perform)(1000000)(S.empty)(R.seat(ensemble)(machines)(groundOf(S.empty))(seats));
  const joint = result.value0.joint;
  console.log(`${changed}/${total} pairs: ${population.instances.length} instances, ${joint.trace.length} commands, ${((performance.now() - t0) / 1000).toFixed(2)} s, ${joint.wakeEvaluations ?? "?"} wake evaluations`);
}
