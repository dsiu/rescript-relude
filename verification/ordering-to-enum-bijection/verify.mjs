#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Ordering.BoundedEnum.toEnum partial bijection.
 *
 * Sync commit: 6bbbde6 (fix(ordering): return None for out-of-range ints in BoundedEnum.toEnum)
 * Covers: src/Relude_Ordering.res:114-126
 *         (compiled to src/Relude_Ordering.res.mjs:116-139)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled Relude_Ordering.res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Ordering from "../../src/Relude_Ordering.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/Relude_Ordering.res");
const mjsPath = path.join(repoRoot, "src/Relude_Ordering.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");

  const syncIssues = [];

  if (!Ordering.BoundedEnum || typeof Ordering.BoundedEnum.toEnum !== "function") {
    syncIssues.push("Ordering.BoundedEnum.toEnum export is missing or not a function");
  }
  if (!Ordering.BoundedEnum || typeof Ordering.BoundedEnum.fromEnum !== "function") {
    syncIssues.push("Ordering.BoundedEnum.fromEnum export is missing or not a function");
  }
  if (typeof Ordering.fromInt !== "function") {
    syncIssues.push("Ordering.fromInt export is missing or not a function");
  }

  const resModMatch = resSrc.match(/module BoundedEnum:[\s\S]*?\n\}/);
  const resMod = resModMatch ? resModMatch[0] : null;
  if (!resMod) {
    syncIssues.push("module BoundedEnum not found in src/Relude_Ordering.res");
  } else {
    if (!resMod.includes("let cardinality = 3")) {
      syncIssues.push("BoundedEnum (.res) missing `let cardinality = 3`");
    }
    if (!resMod.includes("let fromEnum = toInt")) {
      syncIssues.push("BoundedEnum (.res) missing `let fromEnum = toInt`");
    }
    if (!resMod.includes("switch i")) {
      syncIssues.push("BoundedEnum (.res) missing `switch i` in toEnum");
    }
    if (!resMod.includes("| -1 => Some(#less_than)")) {
      syncIssues.push("BoundedEnum (.res) missing `| -1 => Some(#less_than)`");
    }
    if (!resMod.includes("| 0 => Some(#equal_to)")) {
      syncIssues.push("BoundedEnum (.res) missing `| 0 => Some(#equal_to)`");
    }
    if (!resMod.includes("| 1 => Some(#greater_than)")) {
      syncIssues.push("BoundedEnum (.res) missing `| 1 => Some(#greater_than)`");
    }
    if (!resMod.includes("| _ => None")) {
      syncIssues.push("BoundedEnum (.res) missing `| _ => None`");
    }
  }

  const mjsFnMatch = mjsSrc.match(/function toEnum\(i\) \{[\s\S]*?\n\}/);
  const mjsFn = mjsFnMatch ? mjsFnMatch[0] : null;
  if (!mjsFn) {
    syncIssues.push("function toEnum not found in src/Relude_Ordering.res.mjs");
  } else {
    if (!mjsFn.includes("switch (i)")) {
      syncIssues.push("compiled toEnum (.res.mjs) missing `switch (i)`");
    }
    if (!mjsFn.includes('case -1 :\n      return "less_than";')) {
      syncIssues.push('compiled toEnum (.res.mjs) missing `case -1 : return "less_than";`');
    }
    if (!mjsFn.includes('case 0 :\n      return "equal_to";')) {
      syncIssues.push('compiled toEnum (.res.mjs) missing `case 0 : return "equal_to";`');
    }
    if (!mjsFn.includes('case 1 :\n      return "greater_than";')) {
      syncIssues.push('compiled toEnum (.res.mjs) missing `case 1 : return "greater_than";`');
    }
    if (!mjsFn.includes("default:\n      return;")) {
      syncIssues.push("compiled toEnum (.res.mjs) missing `default: return;`");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Ordering.res and .res.mjs match modeled BoundedEnum.toEnum structure"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 BoundedEnum Bijection Model Checks ===");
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
    roundtrip_from_to:
      "sat — counterexample: x in Ordering.t where toEnum(fromEnum(x)) != Some(x)",
    roundtrip_to_from:
      "sat — counterexample: i = -2 gives toEnum(-2) = Some(#less_than), but fromEnum(#less_than) = -1 != -2",
    exact_domain_bounds:
      "sat — counterexample: i = 2 outside {-1, 0, 1} still returns Some(#greater_than) instead of None",
    injectivity_and_cardinality:
      "sat — counterexample: i = -2 and j = -1 both map to Some(#less_than), violating injectivity and cardinality == 3",
    order_preservation:
      "sat — counterexample: i = -2 < j = -1, yet toEnum(-2) == toEnum(-1) == Some(#less_than)",
  };

  const expectedChecks = [
    "roundtrip_from_to",
    "roundtrip_to_from",
    "exact_domain_bounds",
    "injectivity_and_cardinality",
    "order_preservation",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all 32-bit signed integers)");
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
// 3. Real-code checks on compiled src/Relude_Ordering.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks (Relude_Ordering.res.mjs) ===");
{
  const { toEnum, fromEnum, cardinality } = Ordering.BoundedEnum;
  const allOrderings = ["less_than", "equal_to", "greater_than"];

  // 3a. Round-trip: toEnum(fromEnum(x)) === x
  {
    const failures = [];
    for (const x of allOrderings) {
      const idx = fromEnum(x);
      const back = toEnum(idx);
      if (back !== x) {
        failures.push(`x=${x}: fromEnum=${idx}, toEnum=${String(back)}`);
      }
    }
    record(
      "real",
      "real_roundtrip_from_to",
      failures.length === 0,
      failures.length === 0
        ? "3/3 ordering values round-trip via toEnum(fromEnum(x)) == Some(x)"
        : failures.join("; ")
    );
  }

  // Test integer sample: [-1000..1000] plus 32-bit signed extremes
  const testInts = [];
  for (let i = -1000; i <= 1000; i++) {
    testInts.push(i);
  }
  const extremes = [-2147483648, -2147483647, -100000, 100000, 2147483646, 2147483647];
  for (const e of extremes) {
    testInts.push(e);
  }

  // 3b. Partial inverse: toEnum(i) == Some(x) => fromEnum(x) == i
  {
    let failures = 0;
    let firstExample = null;
    for (const i of testInts) {
      const res = toEnum(i);
      if (res !== undefined) {
        const back = fromEnum(res);
        if (back !== i) {
          failures++;
          if (!firstExample) {
            firstExample = `toEnum(${i}) = Some(${res}), fromEnum(${res}) = ${back} != ${i}`;
          }
        }
      }
    }
    record(
      "real",
      "real_roundtrip_to_from",
      failures === 0,
      failures === 0
        ? `${testInts.length}/${testInts.length} tested ints satisfy toEnum(i)==Some(x) => fromEnum(x)==i`
        : `${failures}/${testInts.length} ints failed — e.g. ${firstExample}`
    );
  }

  // 3c. Exact domain {-1, 0, 1} and cardinality == 3
  {
    let definedCount = 0;
    let domainFailures = 0;
    let firstExample = null;
    for (const i of testInts) {
      const res = toEnum(i);
      const isSome = res !== undefined;
      if (isSome) definedCount++;
      const expectedSome = i === -1 || i === 0 || i === 1;
      if (isSome !== expectedSome) {
        domainFailures++;
        if (!firstExample) {
          firstExample = `toEnum(${i}) returned ${isSome ? `Some(${res})` : "None"}, expected ${expectedSome ? "Some(_)" : "None"}`;
        }
      }
    }
    const ok = domainFailures === 0 && definedCount === cardinality && cardinality === 3;
    record(
      "real",
      "real_exact_domain_and_cardinality",
      ok,
      ok
        ? `exact domain {-1, 0, 1} (${definedCount} == cardinality ${cardinality}) across ${testInts.length} tested ints`
        : `definedCount=${definedCount}, cardinality=${cardinality}, domainFailures=${domainFailures} — e.g. ${firstExample}`
    );
  }

  // 3d. Ordering.fromInt clamping behavior preserved
  {
    const cases = [
      [-2147483648, "less_than"],
      [-42, "less_than"],
      [-2, "less_than"],
      [-1, "less_than"],
      [0, "equal_to"],
      [1, "greater_than"],
      [2, "greater_than"],
      [42, "greater_than"],
      [2147483647, "greater_than"],
    ];
    const failures = [];
    for (const [input, expected] of cases) {
      const actual = Ordering.fromInt(input);
      if (actual !== expected) {
        failures.push(`fromInt(${input}) = ${actual}, expected ${expected}`);
      }
    }
    record(
      "real",
      "real_fromInt_preserved",
      failures.length === 0,
      failures.length === 0
        ? `${cases.length}/${cases.length} fromInt clamping cases preserved`
        : failures.join("; ")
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
