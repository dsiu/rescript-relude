#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Float (top, bottom, fractionalPart, round, roundAsInt).
 *
 * Sync commit: f8f485f (Merge pull request #3 from dsiu/fix/throttle-debounce-state-machines)
 * Covers: src/Relude_Float.res:90-96,197-230
 *         (compiled to src/Relude_Float.res.mjs:47-49,124-155)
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
const smtPath = path.join(__dirname, "float_rounding.smt2");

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

  if (typeof ReludeFloat.top !== "number") {
    syncIssues.push("top export is missing or not a number");
  }
  if (typeof ReludeFloat.bottom !== "number") {
    syncIssues.push("bottom export is missing or not a number");
  }
  if (typeof ReludeFloat.fractionalPart !== "function") {
    syncIssues.push("fractionalPart export is missing or not a function");
  }
  if (typeof ReludeFloat.round !== "function") {
    syncIssues.push("round export is missing or not a function");
  }
  if (typeof ReludeFloat.roundAsInt !== "function") {
    syncIssues.push("roundAsInt export is missing or not a function");
  }

  // Check src/Relude_Float.res against modeled baseline
  if (!resSrc.includes("let top: float = Float.Constants.maxValue")) {
    syncIssues.push("src/Relude_Float.res `top` no longer matches modeled `Float.Constants.maxValue`");
  }
  if (!resSrc.includes("let bottom: float = Float.Constants.minValue")) {
    syncIssues.push("src/Relude_Float.res `bottom` no longer matches modeled `Float.Constants.minValue`");
  }
  const resFracMatch = resSrc.match(/let fractionalPart = v => \{[\s\S]*?\n\}/);
  if (!resFracMatch) {
    syncIssues.push("fractionalPart not found in src/Relude_Float.res");
  } else {
    const fn = resFracMatch[0];
    if (!fn.includes("let whole = fromInt(toInt(v))")) {
      syncIssues.push("src/Relude_Float.res `fractionalPart` no longer uses `fromInt(toInt(v))`");
    }
    if (!fn.includes("abs(v >= 0.0 ? v -. whole : v +. abs(whole))")) {
      syncIssues.push("src/Relude_Float.res `fractionalPart` no longer matches modeled subtraction/addition");
    }
  }
  if (!resSrc.includes("let round = v => fractionalPart(v) >= 0.5 ? ceil(v) : floor(v)")) {
    syncIssues.push("src/Relude_Float.res `round` no longer matches modeled `fractionalPart(v) >= 0.5 ? ceil(v) : floor(v)`");
  }
  if (!resSrc.includes("let roundAsInt = v => toInt(round(v))")) {
    syncIssues.push("src/Relude_Float.res `roundAsInt` no longer matches `toInt(round(v))`");
  }

  // Check compiled src/Relude_Float.res.mjs against modeled baseline
  if (!mjsSrc.includes("let top = Number.MAX_VALUE;")) {
    syncIssues.push("src/Relude_Float.res.mjs `top` no longer matches `Number.MAX_VALUE`");
  }
  if (!mjsSrc.includes("let bottom = Number.MIN_VALUE;")) {
    syncIssues.push("src/Relude_Float.res.mjs `bottom` no longer matches `Number.MIN_VALUE`");
  }
  const mjsFracMatch = mjsSrc.match(/function fractionalPart\(v\) \{[\s\S]*?\n\}/);
  if (!mjsFracMatch) {
    syncIssues.push("fractionalPart not found in src/Relude_Float.res.mjs");
  } else {
    const fn = mjsFracMatch[0];
    if (!fn.includes("let whole = v | 0;")) {
      syncIssues.push("src/Relude_Float.res.mjs `fractionalPart` no longer uses `v | 0`");
    }
    if (!fn.includes("return abs(v >= 0.0 ? v - whole : v + abs(whole));")) {
      syncIssues.push("src/Relude_Float.res.mjs `fractionalPart` body drifted from model");
    }
  }
  const mjsRoundMatch = mjsSrc.match(/function round\(v\) \{[\s\S]*?\n\}/);
  if (!mjsRoundMatch) {
    syncIssues.push("round not found in src/Relude_Float.res.mjs");
  } else {
    const fn = mjsRoundMatch[0];
    if (!fn.includes("fractionalPart(v) >= 0.5") || !fn.includes("Math.ceil(v)") || !fn.includes("Math.floor(v)")) {
      syncIssues.push("src/Relude_Float.res.mjs `round` body drifted from model");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Float.res and .res.mjs match modeled top, bottom, fractionalPart, and round"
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
    bottom_is_minimum_finite:
      "sat — counterexample: x = 0.0 (or -1.0); current bottom is Number.MIN_VALUE (5e-324), so bottom <= x is false for zero and all negative floats",
    top_is_maximum_finite:
      "sat — counterexample exists where finite x > top",
    fractional_part_in_unit_interval:
      "sat — counterexample: |v| > 2^31 - 1 (e.g. v = 3000000000.25); toInt(v) wraps via 32-bit `v | 0` to -1294967296, yielding fractionalPart(v) = 4294967296.25 >= 1.0",
    round_nearest_integer:
      "sat — counterexample: negative non-half float in 32-bit range (e.g. v = -1.2 has fractionalPart = 0.2 < 0.5 -> floor(-1.2) = -2.0, |round(v) - v| = 0.8 > 0.5; v = -1.8 -> ceil(-1.8) = -1.0, error = 0.8 > 0.5)",
  };

  const expectedChecks = [
    "bottom_is_minimum_finite",
    "top_is_maximum_finite",
    "fractional_part_in_unit_interval",
    "round_nearest_integer",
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

// 3a. real_top_and_bottom_bounds
{
  const finiteSamples = [
    -Number.MAX_VALUE,
    -1e100,
    -1.0,
    -Number.MIN_VALUE,
    -0.0,
    0.0,
    Number.MIN_VALUE,
    1.0,
    1e100,
    Number.MAX_VALUE,
  ];

  let failures = 0;
  let firstExample = null;
  for (const x of finiteSamples) {
    const ok =
      Number.isFinite(ReludeFloat.bottom) &&
      Number.isFinite(ReludeFloat.top) &&
      ReludeFloat.bottom <= x &&
      x <= ReludeFloat.top;
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `x=${fmtNum(x)}: bottom (${fmtNum(ReludeFloat.bottom)}) <= x <= top (${fmtNum(ReludeFloat.top)}) is false`;
      }
    }
  }

  record(
    "real",
    "real_top_and_bottom_bounds",
    failures === 0,
    failures === 0
      ? `${finiteSamples.length}/${finiteSamples.length} finite floats satisfy bottom <= x <= top`
      : `${failures}/${finiteSamples.length} finite floats failed — e.g. ${firstExample}`
  );
}

// 3b. real_fractional_part_small_range
{
  const smallSamples = [-0.0, 0.0, Number.MIN_VALUE, -Number.MIN_VALUE, 1e-9, -1e-9];
  const fracs = [0, 0.0001, 0.1, 0.2, 0.25, 1 / 3, 0.4999, 0.5, 0.5001, 0.75, 0.8, 0.9999];
  const bases = [0, 1, 2, 7, 12, 42, 100, 314, 999];
  for (const b of bases) {
    for (const f of fracs) {
      const v = b + f;
      if (v <= 1000) {
        smallSamples.push(v);
        if (v !== 0) smallSamples.push(-v);
      }
    }
  }
  smallSamples.push(1000, -1000);

  let failures = 0;
  let firstExample = null;
  for (const v of smallSamples) {
    const fp = ReludeFloat.fractionalPart(v);
    const expected = Math.abs(v) - Math.trunc(Math.abs(v));
    const ok =
      Number.isFinite(fp) &&
      fp >= 0 &&
      fp < 1 &&
      Math.abs(expected - fp) < 1e-12;
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `fractionalPart(${fmtNum(v)}) = ${fmtNum(fp)}, expected ~${fmtNum(expected)}`;
      }
    }
  }

  record(
    "real",
    "real_fractional_part_small_range",
    failures === 0,
    failures === 0
      ? `${smallSamples.length}/${smallSamples.length} floats in [-1000, 1000] satisfy 0 <= fractionalPart(v) < 1 and match |v| - trunc(|v|)`
      : `${failures}/${smallSamples.length} floats failed — e.g. ${firstExample}`
  );
}

// 3c. real_fractional_part_large_floats
{
  const largeSamples = [
    2147483648.25,
    -2147483648.25,
    3000000000.25,
    -3000000000.25,
    1e12 + 0.5,
    -(1e12 + 0.5),
    1e20,
    -1e20,
    Number.MAX_VALUE,
    -Number.MAX_VALUE,
    4294967296.75,
    -4294967296.75,
  ];

  let failures = 0;
  let firstExample = null;
  for (const v of largeSamples) {
    const fp = ReludeFloat.fractionalPart(v);
    const ok = Number.isFinite(fp) && fp >= 0 && fp < 1;
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `fractionalPart(${fmtNum(v)}) = ${fmtNum(fp)} (outside [0, 1))`;
      }
    }
  }

  record(
    "real",
    "real_fractional_part_large_floats",
    failures === 0,
    failures === 0
      ? `${largeSamples.length}/${largeSamples.length} large floats (|v| > 2^31 - 1) satisfy 0 <= fractionalPart(v) < 1`
      : `${failures}/${largeSamples.length} large floats failed — e.g. ${firstExample}`
  );
}

// 3d. real_round_negative_and_positive
{
  const roundSamples = [
    -0.0,
    0.0,
    Number.MIN_VALUE,
    -Number.MIN_VALUE,
    0.5,
    -0.5,
    1.5,
    -1.5,
    -1.2,
    -1.8,
    1.2,
    1.8,
    2147483648.25,
    -2147483648.25,
    3000000000.25,
    -3000000000.25,
    1e12 + 0.5,
    -(1e12 + 0.5),
    1e20,
    -1e20,
    Number.MAX_VALUE,
    -Number.MAX_VALUE,
  ];

  const fracs = [0, 0.01, 0.2, 0.25, 0.49, 0.5, 0.51, 0.75, 0.8, 0.99];
  const bases = [0, 1, 2, 3, 10, 99, 1000];
  for (const b of bases) {
    for (const f of fracs) {
      const v = b + f;
      roundSamples.push(v);
      if (v !== 0) roundSamples.push(-v);
    }
  }

  let failures = 0;
  let firstNegativeExample = null;
  let firstExample = null;

  for (const v of roundSamples) {
    const r = ReludeFloat.round(v);
    const ok =
      Number.isFinite(r) &&
      Number.isInteger(r) &&
      Math.abs(r - v) <= 0.5;
    if (!ok) {
      failures++;
      const desc = `round(${fmtNum(v)}) = ${fmtNum(r)} (|r - v| = ${Math.abs(r - v)})`;
      if (v < 0 && Math.abs(v) < 10 && !firstNegativeExample) {
        firstNegativeExample = desc;
      }
      if (!firstExample) {
        firstExample = desc;
      }
    }
  }

  // Tie-breaking checks (round half towards +infinity, matching Math.round)
  const tieCases = [
    [0.5, 1],
    [-1.5, -1],
    [1.5, 2],
    [-0.5, 0],
  ];
  for (const [v, expected] of tieCases) {
    const r = ReludeFloat.round(v);
    if (r !== expected) {
      failures++;
      if (!firstExample) {
        firstExample = `tie-break round(${fmtNum(v)}) = ${fmtNum(r)}, expected ${expected}`;
      }
    }
  }

  const totalChecks = roundSamples.length + tieCases.length;
  const shownExample = firstNegativeExample ?? firstExample;
  record(
    "real",
    "real_round_negative_and_positive",
    failures === 0,
    failures === 0
      ? `${totalChecks}/${totalChecks} floats (positive, negative, half ties, and large |v| > 2^31-1) satisfy integer output, |round(v) - v| <= 0.5, and tie-breaking`
      : `${failures}/${totalChecks} round checks failed — e.g. ${shownExample}`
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
