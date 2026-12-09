#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO.compose (`<<<` / `andThen` / `>>>`) staging.
 *
 * Sync commit: a74cf31 (Merge origin/rescript-v12 combining PR #21 and PR #23 in src/Relude_IO.res)
 * Covers:
 *   - src/Relude_IO.res:508-909 (composePure, composeThrow, composeSuspend,
 *     composeSuspendIO, composeAsync, composeMap, composeApply, composeFlatMap)
 *   - Compiled JS: src/Relude_IO.res.mjs
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs module).
 * Exit code: 0 if all checks pass, 1 if any check fails.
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
const ioResPath = path.join(repoRoot, "src/Relude_IO.res");
const ioMjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractComposeSectionRes(src) {
  const match = src.match(/and composePure:[\s\S]*?(?=\n@ocaml\.doc\("\nOperator for IO's compose)/);
  return match ? match[0] : null;
}

function extractMjsFunction(src, name) {
  const re = new RegExp(`function ${name}\\([^)]*\\) \\{[\\s\\S]*?\\n\\}`);
  const match = src.match(re);
  return match ? match[0] : null;
}

function runIOSync(io) {
  let settled = null;
  let calls = 0;
  IO.unsafeRunAsync((res) => {
    calls++;
    settled = res;
  }, io);
  return { res: settled, calls };
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const ioRes = fs.readFileSync(ioResPath, "utf8");
  const ioMjs = fs.readFileSync(ioMjsPath, "utf8");
  const syncIssues = [];

  for (const exportName of ["compose", "andThen", "$less$less$less", "$great$great$great"]) {
    if (typeof IO[exportName] !== "function") {
      syncIssues.push(`Relude_IO.${exportName} export is missing or not a function`);
    }
  }

  const composeRes = extractComposeSectionRes(ioRes);
  if (!composeRes) {
    syncIssues.push("compose* section not found in src/Relude_IO.res");
  } else {
    if (/\\">>"\([^)]*(?:getBToC\(\)|getAToB\(\)|r0ToBToC\(r0\)|r0ToAToB\(r0\))/.test(composeRes)) {
      syncIssues.push(
        "src/Relude_IO.res defers thunk/call inside partial application of 3-arg `>>`"
      );
    }
    if (/x\s*=>\s*getAToB\(\)\(x\)/.test(composeRes)) {
      syncIssues.push("src/Relude_IO.res wraps getAToB() inside `x => getAToB()(x)`");
    }
    if (/x\s*=>\s*r0ToAToB\(r0\)\(x\)/.test(composeRes)) {
      syncIssues.push("src/Relude_IO.res wraps r0ToAToB(r0) inside `x => r0ToAToB(r0)(x)`");
    }
  }

  const mjsHelpers = [
    "composePure",
    "composeSuspend",
    "composeSuspendIO",
    "composeAsync",
    "composeMap",
    "composeApply",
    "composeFlatMap",
  ];
  for (const fnName of mjsHelpers) {
    const fnBody = extractMjsFunction(ioMjs, fnName);
    if (!fnBody) {
      syncIssues.push(`function ${fnName} not found in src/Relude_IO.res.mjs`);
      continue;
    }
    if (/\$great\$great\([^)]*(?:getBToC\(\)|getAToB\(\)|r0ToBToC\(r0\)|r0ToAToB\(r0\))/.test(fnBody)) {
      syncIssues.push(
        `${fnName} (.res.mjs) defers thunk/call inside $great$great partial application`
      );
    }
    if (/x\s*=>\s*getAToB\(\)\(x\)/.test(fnBody)) {
      syncIssues.push(`${fnName} (.res.mjs) defers getAToB() inside returned function`);
    }
    if (/x\s*=>\s*r0ToAToB\(r0\)\(x\)/.test(fnBody)) {
      syncIssues.push(`${fnName} (.res.mjs) defers r0ToAToB(r0) inside returned function`);
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.{res,res.mjs} compose* helpers eagerly bind all thunks before returning composed pure functions"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 IO.compose Staging Model Checks ===");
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
    suspend_rhs_evals_once_on_run:
      "sat — counterexample: getBToC() runs 0 times during unsafeRunAsync and K times during fn(x) calls",
    suspend_lhs_evals_once_on_run:
      "sat — counterexample: getAToB() runs 0 times during unsafeRunAsync and K times during fn(x) calls",
    suspend_both_eval_once_on_run:
      "sat — counterexample: getAToB()/getBToC() run 0 times during unsafeRunAsync and K times each during fn(x) calls",
    map_rhs_evals_once_on_run:
      "sat — counterexample: r0ToBToC(r0) runs 0 times during unsafeRunAsync and K times during fn(x) calls",
    apply_rhs_evals_once_on_run:
      "sat — counterexample: r0ToBToC(r0) runs 0 times during unsafeRunAsync and K times during fn(x) calls",
    map_apply_lhs_evals_once_on_run:
      "sat — counterexample: r0ToAToB(r0) runs 0 times during unsafeRunAsync and K times during fn(x) calls",
    throw_rhs_skips_lhs_thunk:
      "sat — counterexample: deferred LHS thunk executed despite RHS Throw",
  };

  const passDetails = {
    suspend_rhs_evals_once_on_run:
      "unsat (PROVED for all K >= 0: RHS Suspend evaluates once during unsafeRunAsync and 0 times per fn(x) call)",
    suspend_lhs_evals_once_on_run:
      "unsat (PROVED for all K >= 0: LHS Suspend evaluates once during unsafeRunAsync and 0 times per fn(x) call)",
    suspend_both_eval_once_on_run:
      "unsat (PROVED for all K >= 0: Suspend+Suspend evaluates each thunk once during unsafeRunAsync and 0 times per fn(x) call)",
    map_rhs_evals_once_on_run:
      "unsat (PROVED for all K >= 0: RHS Map evaluates once during unsafeRunAsync and 0 times per fn(x) call)",
    apply_rhs_evals_once_on_run:
      "unsat (PROVED for all K >= 0: RHS Apply evaluates once during unsafeRunAsync and 0 times per fn(x) call)",
    map_apply_lhs_evals_once_on_run:
      "unsat (PROVED for all K >= 0: LHS Map/Apply evaluates once during unsafeRunAsync and 0 times per fn(x) call)",
    throw_rhs_skips_lhs_thunk:
      "unsat (PROVED for all K >= 0: RHS Throw short-circuits with 0 LHS thunk executions)",
  };

  const expectedChecks = [
    "suspend_rhs_evals_once_on_run",
    "suspend_lhs_evals_once_on_run",
    "suspend_both_eval_once_on_run",
    "map_rhs_evals_once_on_run",
    "apply_rhs_evals_once_on_run",
    "map_apply_lhs_evals_once_on_run",
    "throw_rhs_skips_lhs_thunk",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, passDetails[name]);
    } else if (verdict === "sat") {
      record(
        "z3",
        `z3:${name}`,
        false,
        counterexamples[name] ?? "sat (counterexample exists)"
      );
    } else {
      record("z3", `z3:${name}`, false, `unexpected Z3 output: ${verdict}`);
    }
  }
}

// ============================================================================
// 3. Real-code runtime checks against compiled src/Relude_IO.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

/**
 * Helper: runs `IO.compose(ioBToC, ioAToB)` once, verifies `counts` immediately
 * after `unsafeRunAsync` (before calling `fn`), then invokes `fn` on [10, 20, 30]
 * and verifies outputs and that counts did not change.
 */
function checkComposeCase(issues, label, makeCase) {
  const { ioBToC, ioAToB, getCounts, expectedAfterRun } = makeCase();
  const { res, calls } = runIOSync(IO.compose(ioBToC, ioAToB));

  if (calls !== 1 || res?.TAG !== "Ok" || typeof res._0 !== "function") {
    issues.push(`${label}: expected single Ok(fn), got calls=${calls}, res=${JSON.stringify(res)}`);
    return;
  }

  const afterRun = getCounts();
  if (JSON.stringify(afterRun) !== JSON.stringify(expectedAfterRun)) {
    issues.push(
      `${label}: after unsafeRunAsync expected counts=${JSON.stringify(expectedAfterRun)}, got ${JSON.stringify(afterRun)}`
    );
  }

  const fn = res._0;
  const outputs = [fn(10), fn(20), fn(30)];
  const expectedOutputs = [22, 42, 62]; // (x + 1) * 2
  if (JSON.stringify(outputs) !== JSON.stringify(expectedOutputs)) {
    issues.push(
      `${label}: expected outputs ${JSON.stringify(expectedOutputs)}, got ${JSON.stringify(outputs)}`
    );
  }

  const afterCalls = getCounts();
  if (JSON.stringify(afterCalls) !== JSON.stringify(expectedAfterRun)) {
    issues.push(
      `${label}: after 3 fn(x) calls expected counts=${JSON.stringify(expectedAfterRun)}, got ${JSON.stringify(afterCalls)}`
    );
  }
}

// 3.1 real_compose_suspend_matrix
{
  const issues = [];
  const mkSuspendA = (c) => IO.suspend(() => { c.a++; return (x) => x + 1; });
  const mkSuspendB = (c) => IO.suspend(() => { c.b++; return (y) => y * 2; });
  const pureA = () => IO.pure((x) => x + 1);
  const pureB = () => IO.pure((y) => y * 2);
  const suspendIOA = () => IO.suspendIO(() => IO.pure((x) => x + 1));
  const suspendIOB = () => IO.suspendIO(() => IO.pure((y) => y * 2));
  const asyncA = () => IO.async((cb) => cb({ TAG: "Ok", _0: (x) => x + 1 }));
  const asyncB = () => IO.async((cb) => cb({ TAG: "Ok", _0: (y) => y * 2 }));
  const flatMapA = () => IO.flatMap((n) => IO.pure((x) => x + n), IO.pure(1));
  const flatMapB = () => IO.flatMap((n) => IO.pure((y) => y * n), IO.pure(2));

  const cases = [
    ["compose(Suspend, Pure)", () => { const c = { b: 0 }; return { ioBToC: mkSuspendB(c), ioAToB: pureA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Pure, Suspend)", () => { const c = { a: 0 }; return { ioBToC: pureB(), ioAToB: mkSuspendA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Suspend, Suspend)", () => { const c = { a: 0, b: 0 }; return { ioBToC: mkSuspendB(c), ioAToB: mkSuspendA(c), getCounts: () => [c.a, c.b], expectedAfterRun: [1, 1] }; }],
    ["compose(Suspend, SuspendIO)", () => { const c = { b: 0 }; return { ioBToC: mkSuspendB(c), ioAToB: suspendIOA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(SuspendIO, Suspend)", () => { const c = { a: 0 }; return { ioBToC: suspendIOB(), ioAToB: mkSuspendA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Suspend, Async)", () => { const c = { b: 0 }; return { ioBToC: mkSuspendB(c), ioAToB: asyncA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Async, Suspend)", () => { const c = { a: 0 }; return { ioBToC: asyncB(), ioAToB: mkSuspendA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Suspend, FlatMap)", () => { const c = { b: 0 }; return { ioBToC: mkSuspendB(c), ioAToB: flatMapA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(FlatMap, Suspend)", () => { const c = { a: 0 }; return { ioBToC: flatMapB(), ioAToB: mkSuspendA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
  ];

  for (const [label, makeCase] of cases) {
    checkComposeCase(issues, label, makeCase);
  }

  record(
    "real",
    "real_compose_suspend_matrix",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} Suspend compose combinations evaluated thunks once during unsafeRunAsync and 0 times across 3 fn(x) calls`
      : issues.join("; ")
  );
}

// 3.2 real_compose_map_and_apply_matrix
{
  const issues = [];
  const mkMapA = (c) => IO.map((n) => { c.a++; return (x) => x + n; }, IO.pure(1));
  const mkMapB = (c) => IO.map((n) => { c.b++; return (y) => y * n; }, IO.pure(2));
  const mkApplyA = (c) => IO.apply(IO.pure((n) => { c.a++; return (x) => x + n; }), IO.pure(1));
  const mkApplyB = (c) => IO.apply(IO.pure((n) => { c.b++; return (y) => y * n; }), IO.pure(2));
  const mkSuspendA = (c) => IO.suspend(() => { c.a++; return (x) => x + 1; });
  const pureA = () => IO.pure((x) => x + 1);
  const pureB = () => IO.pure((y) => y * 2);
  const suspendIOA = () => IO.suspendIO(() => IO.pure((x) => x + 1));
  const asyncA = () => IO.async((cb) => cb({ TAG: "Ok", _0: (x) => x + 1 }));
  const asyncB = () => IO.async((cb) => cb({ TAG: "Ok", _0: (y) => y * 2 }));

  const cases = [
    ["compose(Map, Pure)", () => { const c = { b: 0 }; return { ioBToC: mkMapB(c), ioAToB: pureA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Map, Suspend)", () => { const c = { a: 0, b: 0 }; return { ioBToC: mkMapB(c), ioAToB: mkSuspendA(c), getCounts: () => [c.a, c.b], expectedAfterRun: [1, 1] }; }],
    ["compose(Map, SuspendIO)", () => { const c = { b: 0 }; return { ioBToC: mkMapB(c), ioAToB: suspendIOA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Map, Async)", () => { const c = { b: 0 }; return { ioBToC: mkMapB(c), ioAToB: asyncA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Apply, Pure)", () => { const c = { b: 0 }; return { ioBToC: mkApplyB(c), ioAToB: pureA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Apply, Suspend)", () => { const c = { a: 0, b: 0 }; return { ioBToC: mkApplyB(c), ioAToB: mkSuspendA(c), getCounts: () => [c.a, c.b], expectedAfterRun: [1, 1] }; }],
    ["compose(Apply, SuspendIO)", () => { const c = { b: 0 }; return { ioBToC: mkApplyB(c), ioAToB: suspendIOA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Apply, Async)", () => { const c = { b: 0 }; return { ioBToC: mkApplyB(c), ioAToB: asyncA(), getCounts: () => [c.b], expectedAfterRun: [1] }; }],
    ["compose(Pure, Map)", () => { const c = { a: 0 }; return { ioBToC: pureB(), ioAToB: mkMapA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Map, Map)", () => { const c = { a: 0, b: 0 }; return { ioBToC: mkMapB(c), ioAToB: mkMapA(c), getCounts: () => [c.a, c.b], expectedAfterRun: [1, 1] }; }],
    ["compose(Async, Map)", () => { const c = { a: 0 }; return { ioBToC: asyncB(), ioAToB: mkMapA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Pure, Apply)", () => { const c = { a: 0 }; return { ioBToC: pureB(), ioAToB: mkApplyA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
    ["compose(Apply, Apply)", () => { const c = { a: 0, b: 0 }; return { ioBToC: mkApplyB(c), ioAToB: mkApplyA(c), getCounts: () => [c.a, c.b], expectedAfterRun: [1, 1] }; }],
    ["compose(Async, Apply)", () => { const c = { a: 0 }; return { ioBToC: asyncB(), ioAToB: mkApplyA(c), getCounts: () => [c.a], expectedAfterRun: [1] }; }],
  ];

  for (const [label, makeCase] of cases) {
    checkComposeCase(issues, label, makeCase);
  }

  record(
    "real",
    "real_compose_map_and_apply_matrix",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} Map/Apply compose combinations evaluated effects once during unsafeRunAsync and 0 times across 3 fn(x) calls`
      : issues.join("; ")
  );
}

// 3.3 real_compose_infix_and_throw
{
  const issues = [];

  // Test <<< (right-to-left)
  {
    let a = 0;
    let b = 0;
    const ioA = IO.suspend(() => { a++; return (x) => x + 1; });
    const ioB = IO.suspend(() => { b++; return (y) => y * 2; });
    const { res } = runIOSync(IO.$less$less$less(ioB, ioA));
    if (res?.TAG !== "Ok" || a !== 1 || b !== 1) {
      issues.push(`<<<: after run expected (a=1,b=1), got (a=${a},b=${b})`);
    } else {
      const outs = [res._0(10), res._0(20)];
      if (JSON.stringify(outs) !== JSON.stringify([22, 42]) || a !== 1 || b !== 1) {
        issues.push(`<<<: after calls expected [22,42] & (1,1), got ${JSON.stringify(outs)} & (${a},${b})`);
      }
    }
  }

  // Test >>> / andThen (left-to-right)
  {
    let a = 0;
    let b = 0;
    const ioA = IO.suspend(() => { a++; return (x) => x + 1; });
    const ioB = IO.suspend(() => { b++; return (y) => y * 2; });
    const { res } = runIOSync(IO.$great$great$great(ioA, ioB));
    if (res?.TAG !== "Ok" || a !== 1 || b !== 1) {
      issues.push(`>>>: after run expected (a=1,b=1), got (a=${a},b=${b})`);
    } else {
      const outs = [res._0(10), res._0(20)];
      if (JSON.stringify(outs) !== JSON.stringify([22, 42]) || a !== 1 || b !== 1) {
        issues.push(`>>>: after calls expected [22,42] & (1,1), got ${JSON.stringify(outs)} & (${a},${b})`);
      }
    }
  }

  // Test Throw RHS skips LHS Suspend / Map thunks
  {
    let sCount = 0;
    let mCount = 0;
    const r1 = runIOSync(IO.compose(IO.$$throw("err"), IO.suspend(() => { sCount++; return (x) => x + 1; })));
    const r2 = runIOSync(IO.compose(IO.$$throw("err"), IO.map((n) => { mCount++; return (x) => x + n; }, IO.pure(1))));
    if (r1.res?.TAG !== "Error" || r1.res._0 !== "err" || sCount !== 0) {
      issues.push(`compose(Throw, Suspend): expected Error("err") & sCount=0, got ${JSON.stringify(r1.res)} & ${sCount}`);
    }
    if (r2.res?.TAG !== "Error" || r2.res._0 !== "err" || mCount !== 0) {
      issues.push(`compose(Throw, Map): expected Error("err") & mCount=0, got ${JSON.stringify(r2.res)} & ${mCount}`);
    }
  }

  record(
    "real",
    "real_compose_infix_and_throw",
    issues.length === 0,
    issues.length === 0
      ? "<<<, >>>, and Throw short-circuiting match exact staging and error semantics"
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
