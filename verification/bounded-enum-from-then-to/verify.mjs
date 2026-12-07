#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Extensions_BoundedEnum.fromThenToAsList.
 *
 * Sync commit: 1c5e999 (fix(bounded-enum): fix fromThenToAsList termination, bounds, and 32-bit overflow)
 * Covers: src/extensions/Relude_Extensions_BoundedEnum.res:12-46
 *         (compiled to src/extensions/Relude_Extensions_BoundedEnum.res.mjs:26-67)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled Relude_Extensions_BoundedEnum.res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as BoundedEnum from "../../src/extensions/Relude_Extensions_BoundedEnum.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/extensions/Relude_Extensions_BoundedEnum.res");
const mjsPath = path.join(repoRoot, "src/extensions/Relude_Extensions_BoundedEnum.res.mjs");
const smtPath = path.join(__dirname, "bounded_enum.smt2");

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

function makeGuardedEnum(lo, hi, maxToEnumCalls = 50) {
  let toEnumCalls = 0;
  const reset = () => {
    toEnumCalls = 0;
  };
  const E = {
    eq: (a, b) => a === b,
    compare: (a, b) => (a < b ? "less_than" : a > b ? "greater_than" : "equal_to"),
    succ: (a) => (a < hi ? a + 1 : undefined),
    pred: (a) => (a > lo ? a - 1 : undefined),
    bottom: lo,
    top: hi,
    cardinality: hi - lo + 1,
    fromEnum: (a) => a,
    toEnum: (i) => {
      toEnumCalls++;
      if (toEnumCalls > maxToEnumCalls) {
        throw new Error("LOOP_LIMIT_EXCEEDED");
      }
      return i >= lo && i <= hi ? i : undefined;
    },
  };
  const ext = BoundedEnum.BoundedEnumExtensions(E);
  return { ext, reset };
}

/**
 * Exact mathematical reference specification for fromThenToAsList(start, next, finish),
 * computed with BigInt to guarantee zero 32-bit overflow.
 */
function referenceFromThenTo(start, next, finish) {
  const s = BigInt(start);
  const n = BigInt(next);
  const f = BigInt(finish);
  if (s === f) return [start];
  const step = n - s;
  if (s < f && n > s) {
    const out = [];
    for (let cur = s; cur <= f; cur += step) {
      out.push(Number(cur));
    }
    return out;
  }
  if (s > f && n < s) {
    const out = [];
    for (let cur = s; cur >= f; cur += step) {
      out.push(Number(cur));
    }
    return out;
  }
  return [];
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");

  const syncIssues = [];

  if (typeof BoundedEnum.BoundedEnumExtensions !== "function") {
    syncIssues.push("BoundedEnumExtensions export is missing or not a function");
  }

  const resFnMatch = resSrc.match(/let fromThenToAsList:[\s\S]*?\n  \}/);
  const resFn = resFnMatch ? resFnMatch[0] : null;
  if (!resFn) {
    syncIssues.push("fromThenToAsList not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!resFn.includes("switch (E.compare(start, finish), E.compare(next, start))")) {
      syncIssues.push("fromThenToAsList (.res) missing exhaustive `switch (E.compare(start, finish), E.compare(next, start))`");
    }
    if (!resFn.includes("| (#less_than, #greater_than) => run(nextFloat => nextFloat <= finishFloat)")) {
      syncIssues.push("fromThenToAsList (.res) missing forward `(#less_than, #greater_than)` bounds guard");
    }
    if (!resFn.includes("| (#greater_than, #less_than) => run(nextFloat => nextFloat >= finishFloat)")) {
      syncIssues.push("fromThenToAsList (.res) missing backward `(#greater_than, #less_than)` bounds guard");
    }
    if (!resFn.includes("let stepFloat = Float.fromInt(nextInt) -. Float.fromInt(startInt)")) {
      syncIssues.push("fromThenToAsList (.res) missing `stepFloat` float step computation");
    }
    if (!resFn.includes("let nextFloat = currentFloat +. stepFloat")) {
      syncIssues.push("fromThenToAsList (.res) missing `nextFloat` float advance");
    }
    if (!resFn.includes("switch isWithinBounds(nextFloat)")) {
      syncIssues.push("fromThenToAsList (.res) missing `switch isWithinBounds(nextFloat)` guard");
    }
    if (!resFn.includes("switch E.toEnum(Int.fromFloat(nextFloat))")) {
      syncIssues.push("fromThenToAsList (.res) missing `switch E.toEnum(Int.fromFloat(nextFloat))`");
    }
    if (!resFn.includes("List.reverse(nextAcc)")) {
      syncIssues.push("fromThenToAsList (.res) missing `List.reverse(nextAcc)`");
    }
  }

  const mjsFnMatch = mjsSrc.match(/let fromThenToAsList = [\s\S]*?\n  \};/);
  const mjsFn = mjsFnMatch ? mjsFnMatch[0] : null;
  if (!mjsFn) {
    syncIssues.push("fromThenToAsList not found in src/extensions/Relude_Extensions_BoundedEnum.res.mjs");
  } else {
    if (!mjsFn.includes("E.compare(start, finish)") || !mjsFn.includes("E.compare(next, start)")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing `E.compare` direction dispatch");
    }
    if (!mjsFn.includes("let stepFloat = nextInt - startInt;")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing float `let stepFloat = nextInt - startInt;`");
    }
    if (!mjsFn.includes("let nextFloat = currentFloat + stepFloat;")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing float `let nextFloat = currentFloat + stepFloat;`");
    }
    if (!mjsFn.includes("if (!isWithinBounds(nextFloat))")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing `isWithinBounds(nextFloat)` guard");
    }
    if (!mjsFn.includes("E.toEnum(nextFloat | 0)")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing `E.toEnum(nextFloat | 0)`");
    }
    if (!mjsFn.includes("Stdlib_List.reverse(nextAcc)")) {
      syncIssues.push("compiled fromThenToAsList (.res.mjs) missing `Stdlib_List.reverse(nextAcc)`");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/extensions/Relude_Extensions_BoundedEnum.res and .res.mjs match modeled fromThenToAsList structure"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 BoundedEnum Loop Model Checks ===");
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
    termination_ranking:
      "sat — counterexample: start == next != finish (stepInt = 0); loop does not stop and nextInt' = currentInt, so |finish - next'| == |finish - current| (infinite loop)",
    no_boundary_overshoot:
      "sat — counterexample: start=1, next=3, finish=4, hi=12 (stepInt=2); at current=3 < 4, nextInt'=5 is in [1,12] and overshoots finish=4",
    direction_guard:
      "sat — counterexample: start=6, next=7, finish=1, hi=12 (stepInt=+1 while start > finish); loop steps to 7, moving away from finish=1",
    no_32bit_overflow:
      "sat — counterexample: lo=-2147483648, hi=2147483647, start=0, next=1500000000, finish=2147483647, current=1500000000; 32-bit bvadd(1500000000, 1500000000) wraps to -1294967296 inside [lo, hi]",
  };

  const expectedChecks = [
    "termination_ranking",
    "no_boundary_overshoot",
    "direction_guard",
    "no_32bit_overflow",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all 32-bit signed domains & inputs)");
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
// 3. Real-code exhaustive (start, next, finish) check on Relude_Extensions_BoundedEnum.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Exhaustive Checks (Relude_Extensions_BoundedEnum.res.mjs) ===");
{
  const { ext, reset } = makeGuardedEnum(1, 12, 50);

  const buckets = {
    real_valid_exact_endpoints: { total: 0, failures: 0, firstExample: null },
    real_zero_step_terminates: { total: 0, failures: 0, firstExample: null },
    real_interior_finish_no_overshoot: { total: 0, failures: 0, firstExample: null },
    real_wrong_direction_empty: { total: 0, failures: 0, firstExample: null },
  };

  for (let start = 1; start <= 12; start++) {
    for (let next = 1; next <= 12; next++) {
      for (let finish = 1; finish <= 12; finish++) {
        const step = next - start;
        let bucketName;
        if (
          start === finish ||
          (start < finish && step > 0 && (finish - start) % step === 0) ||
          (start > finish && step < 0 && (start - finish) % -step === 0)
        ) {
          bucketName = "real_valid_exact_endpoints";
        } else if (step === 0) {
          bucketName = "real_zero_step_terminates";
        } else if ((start < finish && step > 0) || (start > finish && step < 0)) {
          bucketName = "real_interior_finish_no_overshoot";
        } else {
          bucketName = "real_wrong_direction_empty";
        }

        const bucket = buckets[bucketName];
        bucket.total++;

        const expected = referenceFromThenTo(start, next, finish);
        reset();
        let actual = null;
        let thrown = null;
        try {
          actual = listToArray(ext.fromThenToAsList(start, next, finish));
        } catch (err) {
          thrown = err instanceof Error ? err.message : String(err);
        }

        const ok = thrown === null && arraysEqual(actual, expected);
        if (!ok) {
          bucket.failures++;
          if (!bucket.firstExample) {
            const gotDesc = thrown !== null ? `THREW ${thrown}` : JSON.stringify(actual);
            bucket.firstExample = `(${start}, ${next}, ${finish}) expected ${JSON.stringify(expected)}, got ${gotDesc}`;
          }
        }
      }
    }
  }

  for (const [name, b] of Object.entries(buckets)) {
    record(
      "real_12",
      name,
      b.failures === 0,
      b.failures === 0
        ? `${b.total}/${b.total} triples matched reference spec`
        : `${b.failures}/${b.total} triples failed — e.g. ${b.firstExample}`
    );
  }

  // Extreme 32-bit signed integer bounds check
  const INT32_MIN = -2147483648;
  const INT32_MAX = 2147483647;
  const { ext: ext32, reset: reset32 } = makeGuardedEnum(INT32_MIN, INT32_MAX, 50);

  const extremeValues = [
    INT32_MIN,
    -1500000000,
    -1000000000,
    -1,
    0,
    1,
    1000000000,
    1500000000,
    INT32_MAX,
  ];

  let total32 = 0;
  let failures32 = 0;
  let firstOverflowExample32 = null;
  let firstExample32 = null;

  for (const start of extremeValues) {
    for (const next of extremeValues) {
      for (const finish of extremeValues) {
        // Skip huge valid-direction progressions with > 20 elements (e.g. step=1 across billions)
        const s = BigInt(start);
        const n = BigInt(next);
        const f = BigInt(finish);
        const step = n - s;
        if (s < f && step > 0n && (f - s) / step > 20n) continue;
        if (s > f && step < 0n && (s - f) / -step > 20n) continue;

        total32++;
        const expected = referenceFromThenTo(start, next, finish);
        reset32();
        let actual = null;
        let thrown = null;
        try {
          actual = listToArray(ext32.fromThenToAsList(start, next, finish));
        } catch (err) {
          thrown = err instanceof Error ? err.message : String(err);
        }

        const ok = thrown === null && arraysEqual(actual, expected);
        if (!ok) {
          failures32++;
          const gotDesc = thrown !== null ? `THREW ${thrown}` : JSON.stringify(actual);
          const desc = `(${start}, ${next}, ${finish}) expected ${JSON.stringify(expected)}, got ${gotDesc}`;
          const isValidDirection = (s < n && n <= f) || (f <= n && n < s);
          if (isValidDirection && !firstOverflowExample32) {
            firstOverflowExample32 = desc;
          }
          if (!firstExample32) {
            firstExample32 = desc;
          }
        }
      }
    }
  }

  const shownExample32 = firstOverflowExample32 ?? firstExample32;
  record(
    "real_32bit",
    "real_32bit_extreme_bounds",
    failures32 === 0,
    failures32 === 0
      ? `${total32}/${total32} extreme 32-bit triples matched reference spec`
      : `${failures32}/${total32} extreme 32-bit triples failed — e.g. ${shownExample32}`
  );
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
