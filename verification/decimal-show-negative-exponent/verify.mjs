#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Decimal.show (negative exponents & negative mantissas).
 *
 * Sync commit: 398a977 (fix(decimal): format negative-exponent and negative-mantissa decimals accurately in show)
 * Covers:
 *   - src/Relude_Decimal.res:65-91 (compiled to src/Relude_Decimal.res.mjs:23-55)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Decimal from "../../src/Relude_Decimal.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const decimalResPath = path.join(repoRoot, "src/Relude_Decimal.res");
const decimalMjsPath = path.join(repoRoot, "src/Relude_Decimal.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractShowRes(src) {
  const match = src.match(/let show:[\s\S]*?(?=\n@ocaml\.doc|\nlet\s)/);
  return match ? match[0] : null;
}

function extractShowMjs(src) {
  const match = src.match(/function show\([\s\S]*?\n\}/);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(decimalResPath, "utf8");
  const mjsSrc = fs.readFileSync(decimalMjsPath, "utf8");
  const syncIssues = [];

  if (typeof Decimal.show !== "function") {
    syncIssues.push("Relude_Decimal.show export is missing or not a function");
  }
  if (typeof Decimal.make !== "function") {
    syncIssues.push("Relude_Decimal.make export is missing or not a function");
  }

  const showRes = extractShowRes(resSrc);
  if (!showRes) {
    syncIssues.push("let show not found in src/Relude_Decimal.res");
  } else {
    if (/Int\.abs\b|Math\.Int\.abs\b/.test(showRes)) {
      syncIssues.push(
        "show (.res) uses Int.abs (overflows on Int.bottom = -2147483648)"
      );
    }
    if (!/mantissa\s*<\s*0/.test(showRes) || !/sliceToEnd/.test(showRes)) {
      syncIssues.push(
        "show (.res) does not extract sign & unsigned digits via `mantissa < 0` and `sliceToEnd`"
      );
    }
    if (!/"0\."/.test(showRes) || !/Relude_String\.repeat/.test(showRes)) {
      syncIssues.push(
        "show (.res) does not zero-pad negative-exponent decimals with `\"0.\"` and `Relude_String.repeat`"
      );
    }
  }

  const showMjs = extractShowMjs(mjsSrc);
  if (!showMjs) {
    syncIssues.push("function show not found in src/Relude_Decimal.res.mjs");
  } else {
    if (!/\.slice\(1\)/.test(showMjs)) {
      syncIssues.push("show (.res.mjs) does not strip leading '-' via .slice(1)");
    }
    if (!/"0\."/.test(showMjs)) {
      syncIssues.push("show (.res.mjs) does not emit \"0.\" prefix for small mantissas");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Decimal.{res,res.mjs} show safely extracts sign/digits without Int.abs and zero-pads negative exponents"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Relude_Decimal.show Model Checks ===");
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
    sign_placement_and_syntax:
      'sat — counterexample: negative/small mantissa produces malformed decimal (e.g. ".-5", "-.12", ".5")',
    fractional_length_and_padding:
      'sat — counterexample: fractional part has length < scale and missing "0." / leading zeros',
    exact_decimal_value_preservation:
      'sat — counterexample: printed decimal shifts value by 10x+ (e.g. Decimal(5, -2) -> ".5" = 0.5 != 0.05)',
    int_bottom_and_counterexamples:
      "sat — counterexample: fails documented counterexamples or Int.bottom (-2147483648)",
    non_negative_exponent_preserved:
      "sat — counterexample: exponent >= 0 formatting regressed",
  };

  const passDetails = {
    sign_placement_and_syntax:
      "unsat (PROVED for all canonical mantissas and scale >= 1: starts with '-' iff negative, never '.' or '-.', non-empty whole & frac, exact length)",
    fractional_length_and_padding:
      "unsat (PROVED for all canonical mantissas and scale >= 1: exact fractional length == scale and exact zero-padding)",
    exact_decimal_value_preservation:
      "unsat (PROVED for all canonical mantissas and scale >= 1: sign * int(whole ++ frac) / 10^scale == mantissa * 10^(-scale))",
    int_bottom_and_counterexamples:
      "unsat (PROVED all 12 concrete cases including Int.bottom -2147483648 and Int.top 2147483647)",
    non_negative_exponent_preserved:
      "unsat (PROVED for all canonical mantissas and exp >= 0: exp == 0 and exp > 0 preserved)",
  };

  const expectedChecks = [
    "sign_placement_and_syntax",
    "fractional_length_and_padding",
    "exact_decimal_value_preservation",
    "int_bottom_and_counterexamples",
    "non_negative_exponent_preserved",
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
// 3. Real-code runtime checks against compiled src/Relude_Decimal.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// 3.1 real_counterexamples_negative_exponent
{
  const issues = [];
  const cases = [
    [5, -2, "0.05"],
    [5, -3, "0.005"],
    [-5, -2, "-0.05"],
    [-12, -2, "-0.12"],
    [-12, -3, "-0.012"],
    [0, -2, "0.00"],
    [0, -1, "0.0"],
    [1, -1, "0.1"],
    [-1, -1, "-0.1"],
    [99, -2, "0.99"],
    [-99, -2, "-0.99"],
  ];

  for (const [m, e, expected] of cases) {
    const actual = Decimal.show(Decimal.make(m, e));
    if (actual !== expected) {
      issues.push(
        `Decimal(${m}, ${e}): expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_counterexamples_negative_exponent",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} negative-exponent small/zero/negative mantissa cases matched`
      : issues.join("; ")
  );
}

// 3.2 real_int_bottom_and_top_boundaries
{
  const issues = [];
  const INT_BOTTOM = -2147483648;
  const INT_TOP = 2147483647;
  const cases = [
    [INT_BOTTOM, 0, "-2147483648"],
    [INT_BOTTOM, 2, "-214748364800"],
    [INT_BOTTOM, -1, "-214748364.8"],
    [INT_BOTTOM, -2, "-21474836.48"],
    [INT_BOTTOM, -9, "-2.147483648"],
    [INT_BOTTOM, -10, "-0.2147483648"],
    [INT_BOTTOM, -12, "-0.002147483648"],
    [INT_TOP, 0, "2147483647"],
    [INT_TOP, 2, "214748364700"],
    [INT_TOP, -2, "21474836.47"],
    [INT_TOP, -10, "0.2147483647"],
    [INT_TOP, -12, "0.002147483647"],
  ];

  for (const [m, e, expected] of cases) {
    const actual = Decimal.show(Decimal.make(m, e));
    if (actual !== expected) {
      issues.push(
        `Decimal(${m}, ${e}): expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_int_bottom_and_top_boundaries",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} Int.bottom (-2147483648) & Int.top (2147483647) cases matched without overflow`
      : issues.join("; ")
  );
}

// 3.3 real_non_negative_exponents
{
  const issues = [];
  const cases = [
    [12345, 0, "12345"],
    [-12345, 0, "-12345"],
    [0, 0, "0"],
    [12345, 2, "1234500"],
    [-12345, 2, "-1234500"],
    [0, 1, "0"],
    [0, 5, "0"],
    [5, 3, "5000"],
    [-5, 3, "-5000"],
  ];

  for (const [m, e, expected] of cases) {
    const actual = Decimal.show(Decimal.make(m, e));
    if (actual !== expected) {
      issues.push(
        `Decimal(${m}, ${e}): expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_non_negative_exponents",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} exponent == 0 and exponent > 0 cases preserved`
      : issues.join("; ")
  );
}

// 3.4 real_large_mantissa_negative_exponent
{
  const issues = [];
  const cases = [
    [12345, -1, "1234.5"],
    [12345, -2, "123.45"],
    [12345, -4, "1.2345"],
    [12345, -5, "0.12345"],
    [12345, -6, "0.012345"],
    [-12345, -1, "-1234.5"],
    [-12345, -2, "-123.45"],
    [-12345, -4, "-1.2345"],
    [-12345, -5, "-0.12345"],
    [-12345, -6, "-0.012345"],
  ];

  for (const [m, e, expected] of cases) {
    const actual = Decimal.show(Decimal.make(m, e));
    if (actual !== expected) {
      issues.push(
        `Decimal(${m}, ${e}): expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_large_mantissa_negative_exponent",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} multi-digit positive & negative mantissa cases matched across split/pad boundary`
      : issues.join("; ")
  );
}

// 3.5 real_exhaustive_bigint_rational_equivalence
{
  const issues = [];
  const mantissas = [
    -2147483648,
    -1000000,
    -12345,
    -100,
    -99,
    -12,
    -10,
    -5,
    -1,
    0,
    1,
    5,
    10,
    12,
    99,
    100,
    12345,
    1000000,
    2147483647,
  ];
  const exponents = [-12, -11, -10, -9, -6, -5, -4, -3, -2, -1, 0, 1, 2, 3];
  let totalChecked = 0;

  for (const m of mantissas) {
    for (const e of exponents) {
      totalChecked++;
      const out = Decimal.show(Decimal.make(m, e));
      if (e < 0) {
        const match = /^(-?)([0-9]+)\.([0-9]+)$/.exec(out);
        if (!match) {
          if (issues.length < 5) {
            issues.push(`Decimal(${m}, ${e}): malformed output ${JSON.stringify(out)}`);
          }
          continue;
        }
        const [, sign, whole, frac] = match;
        const expectedSign = m < 0 ? "-" : "";
        if (sign !== expectedSign) {
          if (issues.length < 5) {
            issues.push(`Decimal(${m}, ${e}): wrong sign in ${JSON.stringify(out)}`);
          }
          continue;
        }
        if (frac.length !== -e) {
          if (issues.length < 5) {
            issues.push(
              `Decimal(${m}, ${e}): expected ${-e} fractional digits, got ${frac.length} in ${JSON.stringify(out)}`
            );
          }
          continue;
        }
        const parsedScaled = BigInt(sign + whole + frac);
        if (parsedScaled !== BigInt(m)) {
          if (issues.length < 5) {
            issues.push(
              `Decimal(${m}, ${e}): rational mismatch ${JSON.stringify(out)} (scaled=${parsedScaled} != ${m})`
            );
          }
        }
      } else {
        const match = /^(-?)([0-9]+)$/.exec(out);
        if (!match) {
          if (issues.length < 5) {
            issues.push(`Decimal(${m}, ${e}): malformed integer output ${JSON.stringify(out)}`);
          }
          continue;
        }
        const expectedVal = BigInt(m) * 10n ** BigInt(e);
        if (BigInt(out) !== expectedVal) {
          if (issues.length < 5) {
            issues.push(
              `Decimal(${m}, ${e}): integer mismatch ${JSON.stringify(out)} != ${expectedVal}`
            );
          }
        }
      }
    }
  }

  record(
    "real",
    "real_exhaustive_bigint_rational_equivalence",
    issues.length === 0,
    issues.length === 0
      ? `all ${totalChecked} exhaustive BigInt rational-equivalence & syntax checks matched`
      : `${issues.join("; ")} (checked ${totalChecked})`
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
