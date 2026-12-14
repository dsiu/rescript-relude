#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Float.toPrecision overflow/underflow safety.
 *
 * Sync commit: f8dc99c (fix(float): prevent overflow and underflow to NaN/Infinity in toPrecision)
 * Covers: src/Relude_Float.res:241-287
 *         (compiled to src/Relude_Float.res.mjs:153-196)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled Relude_Float.res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ReludeFloat from "../../src/Relude_Float.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/Relude_Float.res");
const mjsPath = path.join(repoRoot, "src/Relude_Float.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function fmtNum(x) {
  return Object.is(x, -0) ? "-0" : String(x);
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");

  const syncIssues = [];

  if (typeof ReludeFloat.toPrecision !== "function") {
    syncIssues.push("toPrecision export is missing or not a function");
  }

  const resMatch = resSrc.match(/let toPrecision = \(~decimals, num\) =>[\s\S]*?\n  \}/);
  if (!resMatch) {
    syncIssues.push("toPrecision not found in src/Relude_Float.res");
  } else {
    const fn = resMatch[0];
    if (!fn.includes("switch !Float.isFinite(num) || num == 0.0")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing non-finite/zero guard");
    }
    if (!fn.includes("let maxFractionalFloat = 4503599627370496.0")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing 2^52 maxFractionalFloat guard");
    }
    if (!fn.includes("switch d > 324") || !fn.includes("switch d <= 308")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing positive decimal overflow regime dispatch");
    }
    if (!fn.includes("switch d <= -309")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing negative decimal underflow guard (d <= -309)");
    }
    if (!fn.includes("Math.trunc(scaled) /. factor2 /. factor1")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing two-step 309..324 rescaling");
    }
    if (!fn.includes("Math.trunc(scaled) *. scale")) {
      syncIssues.push("src/Relude_Float.res `toPrecision` missing negative-decimal scale multiplication");
    }
  }

  const mjsMatch = mjsSrc.match(/function toPrecision\(decimals, num\) \{[\s\S]*?\n\}/);
  if (!mjsMatch) {
    syncIssues.push("toPrecision not found in src/Relude_Float.res.mjs");
  } else {
    const fn = mjsMatch[0];
    if (!fn.includes("if (!isFinite(num) || num === 0.0)")) {
      syncIssues.push("src/Relude_Float.res.mjs `toPrecision` missing non-finite/zero guard");
    }
    if (!fn.includes("Math.pow(10.0, 162.0)")) {
      syncIssues.push("src/Relude_Float.res.mjs `toPrecision` missing two-step 10^162 factor");
    }
    if (!fn.includes("if (decimals <= -309)")) {
      syncIssues.push("src/Relude_Float.res.mjs `toPrecision` missing decimals <= -309 guard");
    }
    if (!fn.includes("4503599627370496.0")) {
      syncIssues.push("src/Relude_Float.res.mjs `toPrecision` missing 2^52 guard");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Float.res and .res.mjs match modeled post-fix toPrecision"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 IEEE-754 Float64 Model Checks ===");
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
    pow_overflow_returns_finite:
      "sat — counterexample: decimals=309 gives pow=Infinity, so floor(Infinity * num) / Infinity = NaN for every finite num",
    pow_underflow_returns_zero:
      "sat — counterexample: decimals=-324 gives pow=0.0, so floor(0.0 * num) / 0.0 = 0.0 / 0.0 = NaN for every finite num",
    product_overflow_returns_finite:
      "sat — counterexample: decimals=2, num=1e307 gives 100.0 * 1e307 = Infinity, so floor(Infinity) / 100.0 = Infinity",
    negative_decimals_finite:
      "sat — counterexample: decimals=-6, num=Number.MAX_VALUE overflows during scaling",
    nonfinite_and_zero_preserved:
      "sat — counterexample: Infinity or 0.0 at decimals=309 / -324 produces NaN instead of preserving input",
  };

  const expectedChecks = [
    "pow_overflow_returns_finite",
    "pow_underflow_returns_zero",
    "product_overflow_returns_finite",
    "negative_decimals_finite",
    "nonfinite_and_zero_preserved",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all IEEE-754 Float64 values in scope)");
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
// 3. Real-code checks against compiled src/Relude_Float.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Checks (src/Relude_Float.res.mjs) ===");

// 3a. real_normal_cases
{
  const cases = [
    [2, 3.141592, 3.14],
    [4, -4.9999999999, -4.9999],
    [10, 1.1111111111111, 1.1111111111],
    [10, 1.1, 1.1],
    [0, 3.9, 3.0],
    [0, -3.9, -3.0],
    [-1, 11.111, 10.0],
    [-1, -11.111, -10.0],
    [-1, 123.45, 120.0],
    [-2, 123.45, 100.0],
    [-2, -123.45, -100.0],
    [-3, 999.9, 0.0],
  ];

  let failures = 0;
  let firstExample = null;
  for (const [d, num, expected] of cases) {
    const actual = ReludeFloat.toPrecision(d, num);
    if (actual !== expected) {
      failures++;
      if (!firstExample) {
        firstExample = `toPrecision(~decimals=${d}, ${fmtNum(num)}) = ${fmtNum(actual)}, expected ${fmtNum(expected)}`;
      }
    }
  }

  record(
    "real",
    "real_normal_cases",
    failures === 0,
    failures === 0
      ? `${cases.length}/${cases.length} normal positive/zero/negative decimal cases match`
      : `${failures}/${cases.length} normal cases failed — e.g. ${firstExample}`
  );
}

// 3b. real_pow_overflow_large_decimals
{
  const cases = [
    [309, 1.5, 1.5],
    [309, -1.5, -1.5],
    [309, 0.0, 0.0],
    [310, 1e-320, 0.0],
    [312, 1.2345e-310, 1.23e-310],
    [312, -1.2345e-310, -1.23e-310],
    [324, Number.MIN_VALUE, Number.MIN_VALUE],
    [325, Number.MIN_VALUE, Number.MIN_VALUE],
    [325, -Number.MIN_VALUE, -Number.MIN_VALUE],
    [1000, 3.14, 3.14],
    [2147483647, -42.5, -42.5],
  ];

  let failures = 0;
  let firstExample = null;
  for (const [d, num, expected] of cases) {
    const actual = ReludeFloat.toPrecision(d, num);
    const ok = Number.isFinite(actual) && actual === expected;
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `toPrecision(~decimals=${d}, ${fmtNum(num)}) = ${fmtNum(actual)}, expected ${fmtNum(expected)}`;
      }
    }
  }

  record(
    "real",
    "real_pow_overflow_large_decimals",
    failures === 0,
    failures === 0
      ? `${cases.length}/${cases.length} large positive decimals (>= 309) return exact finite results`
      : `${failures}/${cases.length} large-decimal cases failed — e.g. ${firstExample}`
  );
}

// 3c. real_pow_underflow_negative_decimals
{
  const cases = [
    [-308, 1e308, 1e308],
    [-308, -1e308, -1e308],
    [-309, Number.MAX_VALUE, 0.0],
    [-309, -Number.MAX_VALUE, -0.0],
    [-324, 1.5, 0.0],
    [-324, -1.5, -0.0],
    [-325, 1e100, 0.0],
    [-325, -1e100, -0.0],
    [-1000, 42.0, 0.0],
    [-2147483648, Number.MAX_VALUE, 0.0],
    [-2147483648, -Number.MAX_VALUE, -0.0],
  ];

  let failures = 0;
  let firstExample = null;
  for (const [d, num, expected] of cases) {
    const actual = ReludeFloat.toPrecision(d, num);
    const ok = Number.isFinite(actual) && Object.is(actual, expected);
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `toPrecision(~decimals=${d}, ${fmtNum(num)}) = ${fmtNum(actual)}, expected ${fmtNum(expected)}`;
      }
    }
  }

  record(
    "real",
    "real_pow_underflow_negative_decimals",
    failures === 0,
    failures === 0
      ? `${cases.length}/${cases.length} large negative decimals (<= -308, incl. Int.bottom) return exact finite results`
      : `${failures}/${cases.length} negative-decimal cases failed — e.g. ${firstExample}`
  );
}

// 3d. real_product_overflow_and_max_value
{
  const cases = [
    [2, 1e307, 1e307],
    [2, -1e307, -1e307],
    [10, 1e300, 1e300],
    [308, 1e10, 1e10],
    [0, Number.MAX_VALUE, Number.MAX_VALUE],
    [2, Number.MAX_VALUE, Number.MAX_VALUE],
    [2, -Number.MAX_VALUE, -Number.MAX_VALUE],
    [-1, Number.MAX_VALUE, Number.MAX_VALUE],
    [-6, Number.MAX_VALUE, Number.MAX_VALUE],
    [-6, -Number.MAX_VALUE, -Number.MAX_VALUE],
    [-20, Number.MAX_VALUE, Number.MAX_VALUE],
  ];

  let failures = 0;
  let firstExample = null;
  for (const [d, num, expected] of cases) {
    const actual = ReludeFloat.toPrecision(d, num);
    const ok = Number.isFinite(actual) && actual === expected;
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `toPrecision(~decimals=${d}, ${fmtNum(num)}) = ${fmtNum(actual)}, expected ${fmtNum(expected)}`;
      }
    }
  }

  // Also sweep all k in 1..308 for Number.MAX_VALUE and -Number.MAX_VALUE
  let sweepChecked = 0;
  for (let k = 1; k <= 308; k++) {
    for (const v of [Number.MAX_VALUE, -Number.MAX_VALUE]) {
      sweepChecked++;
      const actual = ReludeFloat.toPrecision(-k, v);
      if (!Number.isFinite(actual) || Math.abs(actual) > Math.abs(v)) {
        failures++;
        if (!firstExample) {
          firstExample = `toPrecision(~decimals=${-k}, ${fmtNum(v)}) = ${fmtNum(actual)} (non-finite or grew)`;
        }
      }
    }
  }

  const total = cases.length + sweepChecked;
  record(
    "real",
    "real_product_overflow_and_max_value",
    failures === 0,
    failures === 0
      ? `${total}/${total} product-overflow and MAX_VALUE sweep cases stay finite and bounded`
      : `${failures}/${total} overflow/MAX_VALUE cases failed — e.g. ${firstExample}`
  );
}

// 3e. real_nonfinite_and_signed_zero
{
  const decimalsList = [-2147483648, -324, -309, -1, 0, 1, 2, 308, 309, 325, 2147483647];
  const inputs = [Number.NaN, Number.POSITIVE_INFINITY, Number.NEGATIVE_INFINITY, 0.0, -0.0];

  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const d of decimalsList) {
    for (const v of inputs) {
      total++;
      const actual = ReludeFloat.toPrecision(d, v);
      const ok = Number.isNaN(v) ? Number.isNaN(actual) : Object.is(actual, v);
      if (!ok) {
        failures++;
        if (!firstExample) {
          firstExample = `toPrecision(~decimals=${d}, ${fmtNum(v)}) = ${fmtNum(actual)}, expected ${fmtNum(v)}`;
        }
      }
    }
  }

  record(
    "real",
    "real_nonfinite_and_signed_zero",
    failures === 0,
    failures === 0
      ? `${total}/${total} non-finite and signed-zero cases preserved across all decimal regimes`
      : `${failures}/${total} non-finite/signed-zero cases failed — e.g. ${firstExample}`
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
