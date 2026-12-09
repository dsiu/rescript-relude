#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO nested Apply AST-rewriting & compose semantics.
 *
 * Sync commit: af9fba9 (docs: save prioritized formal verification audit candidates in PROGRESS.md — pre-fix baseline)
 * Covers: src/Relude_IO.res (compiled to src/Relude_IO.res.mjs)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled Relude_IO.res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as IO from "../../src/Relude_IO.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/Relude_IO.res");
const mjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function ok(v) {
  return { TAG: "Ok", _0: v };
}

function err(e) {
  return { TAG: "Error", _0: e };
}

function formatResult(r) {
  if (!r || typeof r !== "object") return String(r);
  if (r.TAG === "Ok") return `Ok(${formatResult(r._0)})`;
  if (r.TAG === "Error") return `Error(${formatResult(r._0)})`;
  return JSON.stringify(r);
}

function deepEqual(a, b) {
  if (Object.is(a, b)) return true;
  if (typeof a !== "object" || typeof b !== "object" || a === null || b === null) {
    return false;
  }
  const keysA = Object.keys(a);
  const keysB = Object.keys(b);
  if (keysA.length !== keysB.length) return false;
  for (const k of keysA) {
    if (!Object.prototype.hasOwnProperty.call(b, k)) return false;
    if (!deepEqual(a[k], b[k])) return false;
  }
  return true;
}

function runSyncOrAsync(io) {
  let result = null;
  let count = 0;
  IO.unsafeRunAsync((res) => {
    result = res;
    count++;
  }, io);
  return { result, count };
}

// ============================================================================
// 1. Code-to-model sync check (pre-fix baseline)
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");

  function extractResFn(name) {
    const re = new RegExp(`(?:let rec|and|let)\\s+${name}\\b[\\s\\S]*?(?=\\n(?:@ocaml\\.doc|let |and |module )|$)`);
    const m = resSrc.match(re);
    return m ? m[0] : null;
  }

  function extractMjsFn(name) {
    const re = new RegExp(`function ${name}\\([^)]*\\) \\{[\\s\\S]*?\\n\\}`);
    const m = mjsSrc.match(re);
    return m ? m[0] : null;
  }

  const requiredExports = [
    "composeSuspendIO",
    "composeAsync",
    "composeApply",
    "catchErrorMap",
    "catchErrorFlatMap",
    "flipMap",
    "flipFlatMap",
    "summonErrorMap",
    "summonErrorFlatMap",
    "unsummonErrorMap",
    "unsummonErrorApply",
    "unsummonErrorFlatMap",
  ];
  const missingExports = requiredExports.filter((fn) => typeof IO[fn] !== "function");

  const syncIssues = [];
  if (missingExports.length > 0) {
    syncIssues.push(`missing JS exports in Relude_IO.res.mjs: ${missingExports.join(", ")}`);
  }

  const catchMap = extractResFn("catchErrorMap");
  const flipMap = extractResFn("flipMap");
  const summonMap = extractResFn("summonErrorMap");
  const unsummonMap = extractResFn("unsummonErrorMap");
  const catchFlatMap = extractResFn("catchErrorFlatMap");
  const flipFlatMap = extractResFn("flipFlatMap");
  const summonFlatMap = extractResFn("summonErrorFlatMap");
  const unsummonApply = extractResFn("unsummonErrorApply");
  const unsummonFlatMap = extractResFn("unsummonErrorFlatMap");
  const compSuspIO = extractResFn("composeSuspendIO");
  const compAsync = extractResFn("composeAsync");
  const compApply = extractResFn("composeApply");

  const compApplyMjs = extractMjsFn("composeApply");

  if (!catchMap || !catchMap.includes('">>>"(ioR1ToR0, pure(r0ToA))')) {
    syncIssues.push("catchErrorMap (.res) no longer matches pre-fix `>>>` rewrite");
  }
  if (!flipMap || !flipMap.includes('">>>"(ioR1ToR0, pure(r0ToA))')) {
    syncIssues.push("flipMap (.res) no longer matches pre-fix `>>>` rewrite");
  }
  if (!summonMap || !summonMap.includes('">>>"(ioR1ToR0, pure(r0ToA))')) {
    syncIssues.push("summonErrorMap (.res) no longer matches pre-fix `>>>` rewrite");
  }
  if (!unsummonMap || !unsummonMap.includes('">>>"(ioR1ToR0, pure(r0ToResultA))')) {
    syncIssues.push("unsummonErrorMap (.res) no longer matches pre-fix `>>>` rewrite");
  }
  if (!catchFlatMap || !catchFlatMap.includes("ioR1ToR0->flatMap")) {
    syncIssues.push("catchErrorFlatMap (.res) no longer matches pre-fix sequential `flatMap` rewrite");
  }
  if (!flipFlatMap || !flipFlatMap.includes("ioR1ToR0->flatMap")) {
    syncIssues.push("flipFlatMap (.res) no longer matches pre-fix sequential `flatMap` rewrite");
  }
  if (!summonFlatMap || !summonFlatMap.includes("ioR1ToR0->flatMap")) {
    syncIssues.push("summonErrorFlatMap (.res) no longer matches pre-fix sequential `flatMap` rewrite");
  }
  if (!unsummonApply || !unsummonApply.includes("ioR0ToResultA")) {
    syncIssues.push("unsummonErrorApply (.res) missing expected pre-fix body");
  }
  if (!unsummonFlatMap || !unsummonFlatMap.includes("ioR1ToR0")) {
    syncIssues.push("unsummonErrorFlatMap (.res) missing expected pre-fix body");
  }
  if (!compSuspIO || !compSuspIO.includes("| Throw(_) as t => t")) {
    syncIssues.push("composeSuspendIO (.res) no longer matches pre-fix `| Throw(_) as t => t`");
  }
  if (!compAsync || !compAsync.includes("| Throw(_) as t => t")) {
    syncIssues.push("composeAsync (.res) no longer matches pre-fix `| Throw(_) as t => t`");
  }
  if (!compApply || !compApply.includes("ioR0ToAToB->flatMap") || !compApplyMjs) {
    syncIssues.push("composeApply (.res/.res.mjs) no longer matches pre-fix sequential `flatMap`");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.res and src/Relude_IO.res.mjs match pre-fix modeled AST rewriters"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Nested Apply & Compose Model Checks ===");
{
  const z3Version = execFileSync("z3", ["--version"], { encoding: "utf8" }).trim();
  console.log(`Tool: ${z3Version}`);

  const smtOut = execFileSync("z3", ["-smt2", smtPath], { encoding: "utf8" });
  const lines = smtOut
    .split(/\r?\n/)
    .map((l) => l.trim())
    .filter(Boolean);

  const parsed = new Map();
  for (let i = 0; i < lines.length; i++) {
    if (lines[i].startsWith("CHECK:")) {
      const name = lines[i].slice("CHECK:".length);
      const verdict = lines[i + 1] ?? "missing";
      parsed.set(name, verdict);
      i++;
    }
  }

  const counterexamples = {
    map_apply_error_precedence:
      "sat — counterexample: ok1=false, ok2=false, val1!=val2 => *Map via composeApply returns left error val1 instead of right error val2 and skips ioE2",
    flatmap_apply_parallelism_and_error:
      "sat — counterexample: okArg=false, effFn=1 => *FlatMap runs ioArg->flatMap(... ioFn ...) and skips ioFn (ranFn=0 != 1)",
    unsummon_apply_and_flatmap_parallelism:
      "sat — counterexample: completedFn=false => unsummonErrorApply/FlatMap does not start ioArg until ioFn completes (startedArg=0 != 1)",
    compose_throw_observational_equivalence:
      "sat — counterexample: okA=false, e1!=e2 => composeSuspendIO/composeAsync on Throw(e2) skips ioAToB (ranA=0) and returns e2 instead of e1",
    compose_apply_rhs_and_lhs_parallelism:
      "sat — counterexample: okF=false, okX=false, valF!=valX => composeApply/composeSuspendIO/composeAsync rewrites Apply into sequential flatMap (wrong error & skipped arg)",
  };

  const expectedChecks = [
    "map_apply_error_precedence",
    "flatmap_apply_parallelism_and_error",
    "unsummon_apply_and_flatmap_parallelism",
    "compose_throw_observational_equivalence",
    "compose_apply_rhs_and_lhs_parallelism",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all modeled inputs & side-effect counts)");
    } else if (verdict === "sat") {
      record("z3", `z3:${name}`, false, counterexamples[name] ?? "sat (counterexample exists)");
    } else {
      record("z3", `z3:${name}`, false, `unexpected Z3 output: ${verdict}`);
    }
  }
}

// ============================================================================
// 3. Real-code runtime checks on compiled Relude_IO.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks (Relude_IO.res.mjs) ===");

// 3a. Bug (a): catchErrorMap / flipMap / summonErrorMap on Map(f, Apply(Apply(Throw("e1"), Throw("e2")), Pure(1)))
{
  const makeNestedMapApply = () =>
    IO.map((x) => x + 1, IO.apply(IO.apply(IO.$$throw("e1"), IO.$$throw("e2")), IO.pure(1)));

  const base = runSyncOrAsync(makeNestedMapApply()).result; // Error("e2")
  const caught = runSyncOrAsync(IO.catchError((e) => IO.pure(`caught:${e}`), makeNestedMapApply())).result;
  const flipped = runSyncOrAsync(IO.flip(makeNestedMapApply())).result;
  const summoned = runSyncOrAsync(IO.summonError(makeNestedMapApply())).result;

  const issues = [];
  if (!deepEqual(base, err("e2"))) {
    issues.push(`base unsafeRunAsync expected Error("e2"), got ${formatResult(base)}`);
  }
  if (!deepEqual(caught, ok("caught:e2"))) {
    issues.push(`catchError expected Ok("caught:e2"), got ${formatResult(caught)}`);
  }
  if (!deepEqual(flipped, ok("e2"))) {
    issues.push(`flip expected Ok("e2"), got ${formatResult(flipped)}`);
  }
  if (!deepEqual(summoned, ok(err("e2")))) {
    issues.push(`summonError expected Ok(Error("e2")), got ${formatResult(summoned)}`);
  }

  record(
    "real",
    "real_map_nested_apply_error_precedence",
    issues.length === 0,
    issues.length === 0
      ? 'catchError, flip, and summonError on Map(_, Apply(Apply(Throw("e1"), Throw("e2")), Pure(1))) all observe "e2" matching unsafeRunAsync'
      : issues.join("; ")
  );
}

// 3b. Bug (b): catchErrorFlatMap / flipFlatMap / summonErrorFlatMap parallelism & side effects
{
  function runWithEffect(transform) {
    let ran = 0;
    const io = IO.flatMap(
      (x) => IO.pure(x),
      IO.apply(
        IO.suspend(() => {
          ran++;
          return (x) => x + 1;
        }),
        IO.$$throw("e2")
      )
    );
    const { result } = runSyncOrAsync(transform(io));
    return { ran, result };
  }

  const base = runWithEffect((io) => io);
  const caught = runWithEffect((io) => IO.catchError((e) => IO.pure(`caught:${e}`), io));
  const flipped = runWithEffect((io) => IO.flip(io));
  const summoned = runWithEffect((io) => IO.summonError(io));

  const issues = [];
  if (base.ran !== 1) issues.push(`unsafeRunAsync ran=${base.ran} (expected 1)`);
  if (caught.ran !== 1 || !deepEqual(caught.result, ok("caught:e2"))) {
    issues.push(`catchError ran=${caught.ran}, result=${formatResult(caught.result)}`);
  }
  if (flipped.ran !== 1 || !deepEqual(flipped.result, ok("e2"))) {
    issues.push(`flip ran=${flipped.ran}, result=${formatResult(flipped.result)}`);
  }
  if (summoned.ran !== 1 || !deepEqual(summoned.result, ok(err("e2")))) {
    issues.push(`summonError ran=${summoned.ran}, result=${formatResult(summoned.result)}`);
  }

  // Also check concurrent async launch under catchError/flip/summonError on FlatMap(_, Apply(asyncFn, asyncArg))
  for (const [label, transform] of [
    ["catchError", (io) => IO.catchError((e) => IO.pure(e), io)],
    ["flip", (io) => IO.flip(io)],
    ["summonError", (io) => IO.summonError(io)],
  ]) {
    let startedFn = false;
    let startedArg = false;
    let cbFn = null;
    let cbArg = null;
    const io = IO.flatMap(
      (x) => IO.pure(x),
      IO.apply(
        IO.async((cb) => {
          startedFn = true;
          cbFn = cb;
        }),
        IO.async((cb) => {
          startedArg = true;
          cbArg = cb;
        })
      )
    );
    const done = [];
    IO.unsafeRunAsync((r) => done.push(r), transform(io));
    if (!startedFn || !startedArg) {
      issues.push(`${label}(FlatMap(_, Apply)) did not launch both async branches in parallel (fn=${startedFn}, arg=${startedArg})`);
    }
    if (cbFn) cbFn(ok((x) => x + 1));
    if (cbArg) cbArg(ok(41));
    if (done.length !== 1) {
      issues.push(`${label}(FlatMap(_, Apply)) expected 1 completion, got ${done.length}`);
    }
  }

  record(
    "real",
    "real_flatmap_apply_parallelism_and_effects",
    issues.length === 0,
    issues.length === 0
      ? "catchError, flip, and summonError on FlatMap(_, Apply) preserve side-effect execution (ran=1) and concurrent async launch"
      : issues.join("; ")
  );
}

// 3c. Bug (b): unsummonErrorApply / unsummonErrorMap / unsummonErrorFlatMap parallelism
{
  const issues = [];

  for (const [label, buildIO] of [
    [
      "unsummonErrorApply",
      (ioFn, ioArg) => IO.unsummonError(IO.apply(ioFn, ioArg)),
    ],
    [
      "unsummonErrorMap",
      (ioFn, ioArg) => IO.unsummonError(IO.map((r) => r, IO.apply(ioFn, ioArg))),
    ],
    [
      "unsummonErrorFlatMap",
      (ioFn, ioArg) => IO.unsummonError(IO.flatMap((r) => IO.pure(r), IO.apply(ioFn, ioArg))),
    ],
  ]) {
    let startedFn = false;
    let startedArg = false;
    let cbFn = null;
    let cbArg = null;
    const ioFn = IO.async((cb) => {
      startedFn = true;
      cbFn = cb;
    });
    const ioArg = IO.async((cb) => {
      startedArg = true;
      cbArg = cb;
    });
    const done = [];
    IO.unsafeRunAsync((r) => done.push(r), buildIO(ioFn, ioArg));
    if (!startedFn || !startedArg) {
      issues.push(`${label} did not launch both branches in parallel (startedFn=${startedFn}, startedArg=${startedArg})`);
    }
    if (cbArg) cbArg(ok(41));
    if (cbFn) cbFn(ok((x) => ok(x + 1)));
    if (done.length !== 1 || !deepEqual(done[0], ok(42))) {
      issues.push(`${label} expected Ok(42), got ${done.length === 1 ? formatResult(done[0]) : `${done.length} calls`}`);
    }
  }

  record(
    "real",
    "real_unsummon_apply_and_flatmap_parallelism",
    issues.length === 0,
    issues.length === 0
      ? "unsummonError on Apply, Map(_, Apply), and FlatMap(_, Apply) launches both async branches in parallel and returns Ok(42)"
      : issues.join("; ")
  );
}

// 3d. Bug (c): compose(Throw("e2"), ioAToB) observational equivalence across constructors
{
  const issues = [];
  let ranSusp = 0;
  let ranAsync = 0;

  const cases = [
    ["Throw", IO.$$throw("e1")],
    ["Map(Throw)", IO.map((x) => x, IO.$$throw("e1"))],
    [
      "SuspendIO(Throw)",
      IO.suspendIO(() => {
        ranSusp++;
        return IO.$$throw("e1");
      }),
    ],
    [
      "Async(Error)",
      IO.async((cb) => {
        ranAsync++;
        cb(err("e1"));
      }),
    ],
    ["Apply(Throw, Pure)", IO.apply(IO.$$throw("e1"), IO.pure(1))],
    ["FlatMap(Throw)", IO.flatMap((x) => IO.pure(x), IO.$$throw("e1"))],
  ];

  for (const [label, ioAToB] of cases) {
    const { result } = runSyncOrAsync(IO.compose(IO.$$throw("e2"), ioAToB));
    if (!deepEqual(result, err("e1"))) {
      issues.push(`compose(Throw("e2"), ${label}) expected Error("e1"), got ${formatResult(result)}`);
    }
  }
  if (ranSusp !== 1) issues.push(`compose(Throw("e2"), SuspendIO) ranSusp=${ranSusp} (expected 1)`);
  if (ranAsync !== 1) issues.push(`compose(Throw("e2"), Async) ranAsync=${ranAsync} (expected 1)`);

  record(
    "real",
    "real_compose_throw_observational_equivalence",
    issues.length === 0,
    issues.length === 0
      ? 'compose(Throw("e2"), ioAToB) consistently runs ioAToB first and observes Error("e1") across all 6 failing constructors'
      : issues.join("; ")
  );
}

// 3e. Bug (a)/(c): composeApply (LHS Apply) and composeSuspendIO/composeAsync (RHS Apply) parallelism & error precedence
{
  const issues = [];

  // LHS Apply: compose(Pure(id), Apply(Throw("e1"), Throw("e2")))
  {
    let ranArg = 0;
    const lhs = IO.apply(
      IO.$$throw("e1"),
      IO.suspendIO(() => {
        ranArg++;
        return IO.$$throw("e2");
      })
    );
    const { result } = runSyncOrAsync(IO.compose(IO.pure((x) => x), lhs));
    if (!deepEqual(result, err("e2")) || ranArg !== 1) {
      issues.push(`composeApply LHS Apply expected Error("e2") with ranArg=1, got ${formatResult(result)} with ranArg=${ranArg}`);
    }
  }

  // RHS Apply under composeSuspendIO and composeAsync
  for (const [label, makeLhs] of [
    ["composeSuspendIO", () => IO.suspendIO(() => IO.pure((x) => x))],
    ["composeAsync", () => IO.async((cb) => cb(ok((x) => x)))],
  ]) {
    let ranArg = 0;
    const rhs = IO.apply(
      IO.$$throw("e1"),
      IO.suspendIO(() => {
        ranArg++;
        return IO.$$throw("e2");
      })
    );
    const { result } = runSyncOrAsync(IO.compose(rhs, makeLhs()));
    if (!deepEqual(result, err("e2")) || ranArg !== 1) {
      issues.push(`${label} RHS Apply expected Error("e2") with ranArg=1, got ${formatResult(result)} with ranArg=${ranArg}`);
    }
  }

  record(
    "real",
    "real_compose_apply_lhs_and_rhs_parallelism",
    issues.length === 0,
    issues.length === 0
      ? 'composeApply (LHS Apply) and composeSuspendIO/composeAsync (RHS Apply) all preserve Apply parallelism (ranArg=1) and right-hand error precedence ("e2")'
      : issues.join("; ")
  );
}

// ============================================================================
// Summary
// ============================================================================
const passedCount = results.filter((r) => r.passed).length;
const failedCount = results.length - passedCount;
const elapsedMs = Math.round(performance.now() - startMs);
console.log(
  `\n=== Summary: ${passedCount} PASS, ${failedCount} FAIL (${results.length} total) in ${elapsedMs}ms ===`
);
process.exit(failedCount === 0 ? 0 : 1);
