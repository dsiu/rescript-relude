#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Int.rangeAsList / rangeAsArray and
 * Relude_Extensions_Enum (fromToAsList, upFromAsList, upFromIncludingAsList,
 * downFromAsList, downFromIncludingAsList).
 *
 * Sync commit: 14adf7f (fix(int,enum): make range and enum list/array builders tail-recursive and O(n))
 * Covers: src/Relude_Int.res:89-119
 *         src/extensions/Relude_Extensions_Enum.res:1-98
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ReludeInt from "../../src/Relude_Int.res.mjs";
import * as ReludeEnum from "../../src/extensions/Relude_Extensions_Enum.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const intResPath = path.join(repoRoot, "src/Relude_Int.res");
const intMjsPath = path.join(repoRoot, "src/Relude_Int.res.mjs");
const enumResPath = path.join(repoRoot, "src/extensions/Relude_Extensions_Enum.res");
const enumMjsPath = path.join(repoRoot, "src/extensions/Relude_Extensions_Enum.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const INT32_MIN = -2147483648;
const INT32_MAX = 2147483647;

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function listToArray(list) {
  const out = [];
  let cur = list;
  while (cur !== 0 && cur !== undefined) {
    out.push(cur.hd);
    cur = cur.tl;
  }
  return out;
}

function arraysEqual(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (a[i] !== b[i]) return false;
  }
  return true;
}

function refRange(start, end_) {
  if (start >= end_) return [];
  const out = [];
  for (let i = start; i < end_; i++) out.push(i);
  return out;
}

function makeIntEnum(lo, hi) {
  const E = {
    eq: (a, b) => a === b,
    compare: (a, b) => (a < b ? "less_than" : a > b ? "greater_than" : "equal_to"),
    succ: (a) => (a < hi ? a + 1 : undefined),
    pred: (a) => (a > lo ? a - 1 : undefined),
  };
  return ReludeEnum.EnumExtensions(E);
}

// ============================================================================
// 1. Code-to-model sync check (post-fix at 14adf7f)
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const intRes = fs.readFileSync(intResPath, "utf8");
  const intMjs = fs.readFileSync(intMjsPath, "utf8");
  const enumRes = fs.readFileSync(enumResPath, "utf8");
  const enumMjs = fs.readFileSync(enumMjsPath, "utf8");

  const syncIssues = [];

  if (typeof ReludeInt.rangeAsList !== "function") {
    syncIssues.push("Relude_Int.rangeAsList export missing");
  }
  if (typeof ReludeInt.rangeAsArray !== "function") {
    syncIssues.push("Relude_Int.rangeAsArray export missing");
  }
  if (typeof ReludeEnum.EnumExtensions !== "function") {
    syncIssues.push("Relude_Extensions_Enum.EnumExtensions export missing");
  }

  // Post-fix rangeAsList: tail-recursive backward loop from end_ - 1 stopping when current <= start
  if (!intRes.includes("go(list{}, end_ - 1)") || !intRes.includes("if current <= start")) {
    syncIssues.push("Relude_Int.res rangeAsList missing backward tail-recursive loop");
  }
  if (!intRes.includes("Array.fromInitializer(~length=end_ - start, i => start + i)")) {
    syncIssues.push("Relude_Int.res rangeAsArray missing Array.fromInitializer O(n) builder");
  }
  const intMjsRangeList = intMjs.match(/function rangeAsList\(start, end_\)[\s\S]*?\n\}/);
  if (!intMjsRangeList || !intMjsRangeList[0].includes("while (true)")) {
    syncIssues.push("Relude_Int.res.mjs rangeAsList is not compiled to a while (true) loop");
  }
  if (!intMjs.includes("Stdlib_Array.fromInitializer(end_ - start | 0, i => start + i | 0)")) {
    syncIssues.push("Relude_Int.res.mjs rangeAsArray missing Stdlib_Array.fromInitializer");
  }

  // Post-fix EnumExtensions: O(1) prepend + List.reverse, zero listAppend calls in functor body
  const enumListAppendRes = (enumRes.match(/listAppend\(current, acc\)/g) || []).length;
  if (enumListAppendRes !== 0) {
    syncIssues.push(`Relude_Extensions_Enum.res still has ${enumListAppendRes} listAppend(current, acc) calls`);
  }
  const enumReverseRes = (enumRes.match(/List\.reverse\(nextAcc\)/g) || []).length;
  if (enumReverseRes !== 7) {
    syncIssues.push(`Relude_Extensions_Enum.res expected 7 List.reverse(nextAcc) calls, found ${enumReverseRes}`);
  }
  const enumListAppendMjs = (enumMjs.match(/listAppend\(current, acc\)/g) || []).length;
  if (enumListAppendMjs !== 0) {
    syncIssues.push(`Relude_Extensions_Enum.res.mjs still has ${enumListAppendMjs} listAppend(current, acc) calls`);
  }
  const enumReverseMjs = (enumMjs.match(/Stdlib_List\.reverse\(nextAcc\)/g) || []).length;
  if (enumReverseMjs !== 7) {
    syncIssues.push(`Relude_Extensions_Enum.res.mjs expected 7 Stdlib_List.reverse(nextAcc) calls, found ${enumReverseMjs}`);
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "Relude_Int and Relude_Extensions_Enum (.res and .res.mjs) match modeled tail-recursive O(n) structure"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Stack, Complexity & Bounds Checks ===");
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
    range_as_list_stack_o1:
      "sat — counterexample: start < end_ produces O(end_ - start) call stack frames (non-tail-recursive)",
    range_as_array_stack_and_linear_work:
      "sat — counterexample: n >= 1 uses n+1 stack frames and n*(n+1)/2 array element copies (O(n) stack, O(n^2) work)",
    enum_list_work_linear:
      "sat — counterexample: n >= 4 performs n*(n+1)/2 > 2*n cons-cell allocations via repeated listAppend (O(n^2))",
    range_bounds_no_int32_wrap:
      "sat — counterexample: 32-bit signed integer wraparound in range boundary arithmetic",
  };

  const expectedChecks = [
    "range_as_list_stack_o1",
    "range_as_array_stack_and_linear_work",
    "enum_list_work_linear",
    "range_bounds_no_int32_wrap",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all 32-bit signed inputs)");
    } else if (verdict === "sat") {
      record("z3", `z3:${name}`, false, counterexamples[name] ?? "sat (counterexample exists)");
    } else {
      record("z3", `z3:${name}`, false, `unexpected Z3 output: ${verdict}`);
    }
  }
}

// ============================================================================
// 3. Real-code checks on compiled Relude_Int.res.mjs & Relude_Extensions_Enum.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Checks (Relude_Int.res.mjs & Relude_Extensions_Enum.res.mjs) ===");

// 3a. Small & 32-bit boundary correctness for rangeAsList & rangeAsArray
{
  const pairs = [];
  for (let s = -5; s <= 5; s++) {
    for (let e = -5; e <= 5; e++) {
      pairs.push([s, e]);
    }
  }
  const boundaryPairs = [
    [INT32_MIN, INT32_MIN],
    [INT32_MIN, INT32_MIN + 1],
    [INT32_MIN, INT32_MIN + 5],
    [INT32_MIN + 5, INT32_MIN],
    [INT32_MAX, INT32_MAX],
    [INT32_MAX - 1, INT32_MAX],
    [INT32_MAX - 5, INT32_MAX],
    [INT32_MAX, INT32_MAX - 5],
    [INT32_MAX, INT32_MIN],
  ];
  const allPairs = [...pairs, ...boundaryPairs];

  let failures = 0;
  let firstErr = "";
  for (const [s, e] of allPairs) {
    const expected = refRange(s, e);
    const gotList = listToArray(ReludeInt.rangeAsList(s, e));
    const gotArr = ReludeInt.rangeAsArray(s, e);
    if (!arraysEqual(gotList, expected) || !arraysEqual(gotArr, expected)) {
      failures++;
      if (!firstErr) {
        firstErr = `(${s}, ${e}) expected ${JSON.stringify(expected)}, got list=${JSON.stringify(gotList)} arr=${JSON.stringify(gotArr)}`;
      }
    }
  }
  record(
    "real",
    "real_int_range_correctness",
    failures === 0,
    failures === 0
      ? `${allPairs.length}/${allPairs.length} small & INT32 boundary pairs matched`
      : `${failures}/${allPairs.length} failed — e.g. ${firstErr}`
  );
}

// 3b. Large rangeAsList stack safety (50,000 elements)
{
  const N = 50000;
  let passed = false;
  let detail = "";
  try {
    const t0 = performance.now();
    const xs = ReludeInt.rangeAsList(0, N);
    const dt = (performance.now() - t0).toFixed(1);
    const arr = listToArray(xs);
    let ok = arr.length === N && arr[0] === 0 && arr[N - 1] === N - 1;
    if (ok) {
      for (let i = 0; i < N; i++) {
        if (arr[i] !== i) {
          ok = false;
          break;
        }
      }
    }
    passed = ok;
    detail = ok
      ? `rangeAsList(0, ${N}) succeeded with exact ${N} elements in ${dt}ms`
      : `rangeAsList(0, ${N}) returned wrong elements (len=${arr.length})`;
  } catch (err) {
    passed = false;
    detail = `THREW ${err instanceof Error ? `${err.name}: ${err.message}` : String(err)}`;
  }
  record("real", "real_int_range_as_list_large_stack_safe", passed, detail);
}

// 3c. Large rangeAsArray stack safety & O(n) time (50,000 elements)
{
  const N = 50000;
  let passed = false;
  let detail = "";
  try {
    const t0 = performance.now();
    const arr = ReludeInt.rangeAsArray(0, N);
    const dt = (performance.now() - t0).toFixed(1);
    let ok = arr.length === N && arr[0] === 0 && arr[N - 1] === N - 1;
    if (ok) {
      for (let i = 0; i < N; i++) {
        if (arr[i] !== i) {
          ok = false;
          break;
        }
      }
    }
    passed = ok;
    detail = ok
      ? `rangeAsArray(0, ${N}) succeeded with exact ${N} elements in ${dt}ms`
      : `rangeAsArray(0, ${N}) returned wrong elements (len=${arr.length})`;
  } catch (err) {
    passed = false;
    detail = `THREW ${err instanceof Error ? `${err.name}: ${err.message}` : String(err)}`;
  }
  record("real", "real_int_range_as_array_large_stack_safe", passed, detail);
}

// 3d. EnumExtensions correctness (all 5 functions on [0..10] + Relude_Int INT32 boundaries)
{
  const ext = makeIntEnum(0, 10);
  let total = 0;
  let failures = 0;
  let firstErr = "";

  const check = (label, gotList, expected) => {
    total++;
    const got = listToArray(gotList);
    if (!arraysEqual(got, expected)) {
      failures++;
      if (!firstErr) {
        firstErr = `${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(got)}`;
      }
    }
  };

  for (let s = 0; s <= 10; s++) {
    for (let f = 0; f <= 10; f++) {
      const exp = [];
      if (s <= f) {
        for (let i = s; i <= f; i++) exp.push(i);
      } else {
        for (let i = s; i >= f; i--) exp.push(i);
      }
      check(`fromToAsList(${s},${f})`, ext.fromToAsList(s, f), exp);
    }
    const up = [];
    for (let i = s + 1; i <= 10; i++) up.push(i);
    check(`upFromAsList(${s})`, ext.upFromAsList(s), up);
    check(`upFromIncludingAsList(${s})`, ext.upFromIncludingAsList(s), [s, ...up]);

    const down = [];
    for (let i = s - 1; i >= 0; i--) down.push(i);
    check(`downFromAsList(${s})`, ext.downFromAsList(s), down);
    check(`downFromIncludingAsList(${s})`, ext.downFromIncludingAsList(s), [s, ...down]);
  }

  // Relude_Int Enum boundary tests near INT32_MIN and INT32_MAX
  check("Int.fromToAsList(MIN,MIN)", ReludeInt.fromToAsList(INT32_MIN, INT32_MIN), [INT32_MIN]);
  check(
    "Int.fromToAsList(MIN,MIN+2)",
    ReludeInt.fromToAsList(INT32_MIN, INT32_MIN + 2),
    [INT32_MIN, INT32_MIN + 1, INT32_MIN + 2]
  );
  check(
    "Int.fromToAsList(MIN+2,MIN)",
    ReludeInt.fromToAsList(INT32_MIN + 2, INT32_MIN),
    [INT32_MIN + 2, INT32_MIN + 1, INT32_MIN]
  );
  check("Int.fromToAsList(MAX,MAX)", ReludeInt.fromToAsList(INT32_MAX, INT32_MAX), [INT32_MAX]);
  check(
    "Int.fromToAsList(MAX-2,MAX)",
    ReludeInt.fromToAsList(INT32_MAX - 2, INT32_MAX),
    [INT32_MAX - 2, INT32_MAX - 1, INT32_MAX]
  );
  check(
    "Int.fromToAsList(MAX,MAX-2)",
    ReludeInt.fromToAsList(INT32_MAX, INT32_MAX - 2),
    [INT32_MAX, INT32_MAX - 1, INT32_MAX - 2]
  );
  check("Int.upFromAsList(MAX)", ReludeInt.upFromAsList(INT32_MAX), []);
  check("Int.upFromIncludingAsList(MAX)", ReludeInt.upFromIncludingAsList(INT32_MAX), [INT32_MAX]);
  check("Int.downFromAsList(MIN)", ReludeInt.downFromAsList(INT32_MIN), []);
  check("Int.downFromIncludingAsList(MIN)", ReludeInt.downFromIncludingAsList(INT32_MIN), [INT32_MIN]);

  record(
    "real",
    "real_enum_correctness",
    failures === 0,
    failures === 0
      ? `${total}/${total} EnumExtensions & Int.Enum boundary cases matched`
      : `${failures}/${total} failed — e.g. ${firstErr}`
  );
}

// 3e. EnumExtensions O(n) linear scaling & 50,000-element stack safety
{
  const probeExt = makeIntEnum(0, 8000);
  const tProbe0 = performance.now();
  probeExt.fromToAsList(0, 8000);
  const probeMs = performance.now() - tProbe0;

  if (probeMs > 25) {
    record(
      "real",
      "real_enum_large_linear_time",
      false,
      `quadratic O(n^2) detected: fromToAsList(0, 8000) took ${probeMs.toFixed(1)}ms (> 25ms linear budget); skipped 50,000-element run`
    );
  } else {
    const N = 50000;
    const bigExt = makeIntEnum(0, N - 1);
    const t0 = performance.now();
    const asc = listToArray(bigExt.fromToAsList(0, N - 1));
    const desc = listToArray(bigExt.fromToAsList(N - 1, 0));
    const upExcl = listToArray(bigExt.upFromAsList(0));
    const upIncl = listToArray(bigExt.upFromIncludingAsList(0));
    const downExcl = listToArray(bigExt.downFromAsList(N - 1));
    const downIncl = listToArray(bigExt.downFromIncludingAsList(N - 1));
    const totalMs = performance.now() - t0;

    let ok =
      asc.length === N &&
      desc.length === N &&
      upExcl.length === N - 1 &&
      upIncl.length === N &&
      downExcl.length === N - 1 &&
      downIncl.length === N &&
      asc[0] === 0 &&
      asc[N - 1] === N - 1 &&
      desc[0] === N - 1 &&
      desc[N - 1] === 0 &&
      upExcl[0] === 1 &&
      upExcl[N - 2] === N - 1 &&
      upIncl[0] === 0 &&
      upIncl[N - 1] === N - 1 &&
      downExcl[0] === N - 2 &&
      downExcl[N - 2] === 0 &&
      downIncl[0] === N - 1 &&
      downIncl[N - 1] === 0;

    if (ok) {
      for (let i = 0; i < N; i++) {
        if (asc[i] !== i || desc[i] !== N - 1 - i) {
          ok = false;
          break;
        }
      }
    }

    const withinBudget = totalMs < 2000;
    record(
      "real",
      "real_enum_large_linear_time",
      ok && withinBudget,
      ok && withinBudget
        ? `all 6 x ${N}-element EnumExtensions builders matched in ${totalMs.toFixed(1)}ms (probe(8000)=${probeMs.toFixed(1)}ms)`
        : !ok
          ? `element mismatch on ${N}-element EnumExtensions builders`
          : `exceeded linear time budget: ${totalMs.toFixed(1)}ms`
    );
  }
}

// ============================================================================
// 4. Summary
// ============================================================================
const passedCount = results.filter((r) => r.passed).length;
const failedCount = results.length - passedCount;
const elapsedMs = (performance.now() - startMs).toFixed(1);

console.log("\n=== Summary ===");
console.log(
  `Total: ${results.length} checks | PASS: ${passedCount} | FAIL: ${failedCount} | Elapsed: ${elapsedMs}ms`
);

process.exit(failedCount === 0 ? 0 : 1);
