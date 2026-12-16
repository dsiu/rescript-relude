#!/usr/bin/env node
/**
 * Formal verification suite for strict full-string numeric parsing in Relude:
 *   - Relude_Int.fromString
 *   - Relude_Float.fromString
 *   - Relude_String.toInt
 *   - Relude_String.toFloat
 *
 * Sync commit: 8a00f21 (fix(int,float,string): restore strict full-string numeric parsing)
 * Covers: src/Relude_Int.res:249-274
 *         src/Relude_Float.res:324-334
 *         src/Relude_String.res:761,788
 *         (compiled to src/Relude_{Int,Float,String}.res.mjs)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ReludeInt from "../../src/Relude_Int.res.mjs";
import * as ReludeFloat from "../../src/Relude_Float.res.mjs";
import * as ReludeString from "../../src/Relude_String.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const intResPath = path.join(repoRoot, "src/Relude_Int.res");
const intMjsPath = path.join(repoRoot, "src/Relude_Int.res.mjs");
const floatResPath = path.join(repoRoot, "src/Relude_Float.res");
const floatMjsPath = path.join(repoRoot, "src/Relude_Float.res.mjs");
const stringResPath = path.join(repoRoot, "src/Relude_String.res");
const stringMjsPath = path.join(repoRoot, "src/Relude_String.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function fmtOpt(v) {
  if (v === undefined) return "None";
  if (Object.is(v, -0)) return "Some(-0)";
  return `Some(${String(v)})`;
}

// ============================================================================
// 1. Code-to-model sync check (post-fix)
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const intRes = fs.readFileSync(intResPath, "utf8");
  const intMjs = fs.readFileSync(intMjsPath, "utf8");
  const floatRes = fs.readFileSync(floatResPath, "utf8");
  const floatMjs = fs.readFileSync(floatMjsPath, "utf8");
  const stringRes = fs.readFileSync(stringResPath, "utf8");
  const stringMjs = fs.readFileSync(stringMjsPath, "utf8");

  const syncIssues = [];

  if (typeof ReludeInt.fromString !== "function") {
    syncIssues.push("Relude_Int.fromString export is missing or not a function");
  }
  if (typeof ReludeFloat.fromString !== "function") {
    syncIssues.push("Relude_Float.fromString export is missing or not a function");
  }
  if (typeof ReludeString.toInt !== "function") {
    syncIssues.push("Relude_String.toInt export is missing or not a function");
  }
  if (typeof ReludeString.toFloat !== "function") {
    syncIssues.push("Relude_String.toFloat export is missing or not a function");
  }

  if (
    !intRes.includes('let decimalIntRegex = %re("/^[+-]?[0-9]+$/")') ||
    !intRes.includes('let hexIntRegex = %re("/^[+-]?0[xX][0-9a-fA-F]+$/")') ||
    !intRes.includes('let octalIntRegex = %re("/^[+-]?0[oO][0-7]+$/")') ||
    !intRes.includes('let binaryIntRegex = %re("/^[+-]?0[bB][01]+$/")') ||
    !intRes.includes("Int.fromString(s, ~radix=10)") ||
    !intRes.includes("Int.fromString(s, ~radix=16)") ||
    !intRes.includes("Int.fromString(~radix=8)") ||
    !intRes.includes("Int.fromString(~radix=2)")
  ) {
    syncIssues.push("src/Relude_Int.res `fromString` missing expected strict regex/radix checks");
  }
  if (
    !intMjs.includes("Stdlib_Int.fromString(s, 10)") ||
    !intMjs.includes("Stdlib_Int.fromString(s, 16)") ||
    !intMjs.includes("Stdlib_Int.fromString(s.replace(octalPrefixRegex, \"\"), 8)") ||
    !intMjs.includes("Stdlib_Int.fromString(s.replace(binaryPrefixRegex, \"\"), 2)")
  ) {
    syncIssues.push("src/Relude_Int.res.mjs `fromString` missing expected compiled strict radix paths");
  }
  if (
    !floatRes.includes(
      '"/^[+-]?(?:(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?|Infinity)$/"'
    ) ||
    !floatRes.includes("switch RegExp.test(strictFloatRegex, s)")
  ) {
    syncIssues.push("src/Relude_Float.res `fromString` missing expected strict float regex check");
  }
  if (!floatMjs.includes("if (strictFloatRegex.test(s))") || !floatMjs.includes("Stdlib_Float.fromString(s)")) {
    syncIssues.push("src/Relude_Float.res.mjs `fromString` missing expected compiled strict float check");
  }
  if (!stringRes.includes("let toInt: string => option<int> = Relude_Int.fromString")) {
    syncIssues.push("src/Relude_String.res `toInt` does not delegate to Relude_Int.fromString");
  }
  if (!stringRes.includes("let toFloat: string => option<float> = Relude_Float.fromString")) {
    syncIssues.push("src/Relude_String.res `toFloat` does not delegate to Relude_Float.fromString");
  }
  if (
    !stringMjs.includes("let toInt = Relude_Int.fromString;") ||
    !stringMjs.includes("let toFloat = Relude_Float.fromString;")
  ) {
    syncIssues.push("src/Relude_String.res.mjs `toInt`/`toFloat` do not delegate to Relude_Int/Relude_Float");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_{Int,Float,String}.res and .res.mjs match modeled post-fix strict parsers"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Regular-Language Grammar Checks ===");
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
    int_rejects_trailing_junk:
      'sat — counterexample: parseInt accepts trailing junk like "3z", "57.3", "3dozen"',
    int_accepts_only_strict_grammar:
      'sat — counterexample: parseInt accepts leading/trailing whitespace and trailing junk, and fails on octal/binary ("0o17", "0b101")',
    float_rejects_trailing_junk:
      'sat — counterexample: parseFloat accepts trailing junk like "3.14a" and "3.4.5"',
    float_accepts_only_strict_grammar:
      'sat — counterexample: parseFloat accepts leading/trailing whitespace, "0x1a", "1e", "Infinitya"',
    string_delegation_equivalence:
      'sat — counterexample: String.toInt / String.toFloat call permissive stdlib parsers instead of strict grammars',
  };

  const expectedChecks = [
    "int_rejects_trailing_junk",
    "int_accepts_only_strict_grammar",
    "float_rejects_trailing_junk",
    "float_accepts_only_strict_grammar",
    "string_delegation_equivalence",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all symbolic strings)");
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
// 3. Real-code checks against compiled .res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Checks (src/Relude_{Int,Float,String}.res.mjs) ===");

const validIntCases = [
  ["0", 0],
  ["-0", 0],
  ["+0", 0],
  ["3", 3],
  ["57", 57],
  ["+57", 57],
  ["-57", -57],
  ["010", 10],
  ["000000000042", 42],
  ["0x1a", 26],
  ["0X1A", 26],
  ["-0x1a", -26],
  ["+0x1a", 26],
  ["0x0", 0],
  ["0x7fffffff", 2147483647],
  ["-0x80000000", -2147483648],
  ["0o17", 15],
  ["-0o17", -15],
  ["+0O77", 63],
  ["0o0", 0],
  ["0o17777777777", 2147483647],
  ["-0o20000000000", -2147483648],
  ["0b101", 5],
  ["-0B101", -5],
  ["+0b0", 0],
  ["2147483647", 2147483647],
  ["-2147483648", -2147483648],
  ["2147483648", undefined],
  ["-2147483649", undefined],
  ["999999999999", undefined],
  ["0x80000000", undefined],
  ["0o20000000000", undefined],
];

// 3a. real_int_valid_and_bounds
{
  let failures = 0;
  let firstExample = null;
  for (const [input, expected] of validIntCases) {
    const actual = ReludeInt.fromString(input);
    const ok = Object.is(actual, expected);
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `Int.fromString(${JSON.stringify(input)}) = ${fmtOpt(actual)}, expected ${fmtOpt(expected)}`;
      }
    }
  }
  record(
    "real",
    "real_int_valid_and_bounds",
    failures === 0,
    failures === 0
      ? `${validIntCases.length}/${validIntCases.length} valid decimal/hex/octal/binary and 32-bit bound cases match`
      : `${failures}/${validIntCases.length} cases failed — e.g. ${firstExample}`
  );
}

const invalidIntCases = [
  "",
  " ",
  "\t",
  " 57",
  "57 ",
  "\t57",
  "57\n",
  "3z",
  "3a",
  "3dozen",
  "57.3",
  "3.14",
  "3.0",
  "1e2",
  "1_000",
  "abc",
  "+",
  "-",
  ".",
  "0x",
  "-0x",
  "0x1g",
  "0x1.5",
  "0o",
  "0o18",
  "0b",
  "0b102",
  "Infinity",
  "-Infinity",
  "NaN",
];

// 3b. real_int_rejects_invalid_and_junk
{
  let failures = 0;
  let firstExample = null;
  for (const input of invalidIntCases) {
    const actual = ReludeInt.fromString(input);
    if (actual !== undefined) {
      failures++;
      if (!firstExample) {
        firstExample = `Int.fromString(${JSON.stringify(input)}) = ${fmtOpt(actual)}, expected None`;
      }
    }
  }
  record(
    "real",
    "real_int_rejects_invalid_and_junk",
    failures === 0,
    failures === 0
      ? `${invalidIntCases.length}/${invalidIntCases.length} invalid/trailing-junk int inputs return None`
      : `${failures}/${invalidIntCases.length} invalid inputs accepted — e.g. ${firstExample}`
  );
}

const validFloatCases = [
  ["0", 0],
  ["-0", -0],
  ["+0", 0],
  ["3", 3],
  ["3.14", 3.14],
  ["1000.0", 1000],
  ["-5.25E2", -525],
  ["+5.25e-2", 0.0525],
  [".5", 0.5],
  ["-.5", -0.5],
  ["+.5", 0.5],
  ["5.", 5],
  ["-5.", -5],
  ["5.e2", 500],
  [".5e2", 50],
  ["123400000", 123400000],
  ["Infinity", Number.POSITIVE_INFINITY],
  ["+Infinity", Number.POSITIVE_INFINITY],
  ["-Infinity", Number.NEGATIVE_INFINITY],
  ["1e309", Number.POSITIVE_INFINITY],
  ["-1e309", Number.NEGATIVE_INFINITY],
  ["1e-324", 0],
];

// 3c. real_float_valid_and_special
{
  let failures = 0;
  let firstExample = null;
  for (const [input, expected] of validFloatCases) {
    const actual = ReludeFloat.fromString(input);
    const ok = Object.is(actual, expected);
    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `Float.fromString(${JSON.stringify(input)}) = ${fmtOpt(actual)}, expected ${fmtOpt(expected)}`;
      }
    }
  }
  record(
    "real",
    "real_float_valid_and_special",
    failures === 0,
    failures === 0
      ? `${validFloatCases.length}/${validFloatCases.length} valid decimal, scientific, and signed Infinity float cases match`
      : `${failures}/${validFloatCases.length} cases failed — e.g. ${firstExample}`
  );
}

const invalidFloatCases = [
  "",
  " ",
  "\t",
  " 3.14",
  "3.14 ",
  "\t3.14",
  "3.14\n",
  "3.14a",
  "3.4.5",
  "abc",
  ".",
  "+",
  "-",
  "+.",
  "-.",
  "1e",
  "1e+",
  "1e-",
  "1E",
  "1e2.5",
  "1e2a",
  "0x1a",
  "1_000.5",
  "Infinitya",
  "Infinity ",
  " Infinity",
  "infinity",
  "NaN",
  "nan",
];

// 3d. real_float_rejects_invalid_and_junk
{
  let failures = 0;
  let firstExample = null;
  for (const input of invalidFloatCases) {
    const actual = ReludeFloat.fromString(input);
    if (actual !== undefined) {
      failures++;
      if (!firstExample) {
        firstExample = `Float.fromString(${JSON.stringify(input)}) = ${fmtOpt(actual)}, expected None`;
      }
    }
  }
  record(
    "real",
    "real_float_rejects_invalid_and_junk",
    failures === 0,
    failures === 0
      ? `${invalidFloatCases.length}/${invalidFloatCases.length} invalid/trailing-junk float inputs return None`
      : `${failures}/${invalidFloatCases.length} invalid inputs accepted — e.g. ${firstExample}`
  );
}

// 3e. real_string_delegation_parity
{
  const corpus = [
    ...new Set([
      ...validIntCases.map(([s]) => s),
      ...invalidIntCases,
      ...validFloatCases.map(([s]) => s),
      ...invalidFloatCases,
    ]),
  ];

  let failures = 0;
  let firstExample = null;
  for (const input of corpus) {
    const intA = ReludeInt.fromString(input);
    const intB = ReludeString.toInt(input);
    if (!Object.is(intA, intB)) {
      failures++;
      if (!firstExample) {
        firstExample = `String.toInt(${JSON.stringify(input)}) = ${fmtOpt(intB)} !== Int.fromString = ${fmtOpt(intA)}`;
      }
    }

    const floatA = ReludeFloat.fromString(input);
    const floatB = ReludeString.toFloat(input);
    if (!Object.is(floatA, floatB)) {
      failures++;
      if (!firstExample) {
        firstExample = `String.toFloat(${JSON.stringify(input)}) = ${fmtOpt(floatB)} !== Float.fromString = ${fmtOpt(floatA)}`;
      }
    }
  }

  record(
    "real",
    "real_string_delegation_parity",
    failures === 0,
    failures === 0
      ? `${corpus.length}/${corpus.length} inputs match across String.toInt==Int.fromString and String.toFloat==Float.fromString`
      : `${failures} parity mismatches — e.g. ${firstExample}`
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
