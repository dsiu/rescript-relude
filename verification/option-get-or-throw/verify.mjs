#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Option_Base.getOrThrow.
 *
 * Sync commit: 15cf4c8 (fix(option): throw on None in Relude_Option_Base.getOrThrow)
 * Covers:
 *   - src/option/Relude_Option_Base.res:116-121 (compiled to src/option/Relude_Option_Base.res.mjs:51-53)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs module).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Primitive_option from "@rescript/runtime/lib/es6/Primitive_option.js";
import * as OptionBase from "../../src/option/Relude_Option_Base.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const optionResPath = path.join(repoRoot, "src/option/Relude_Option_Base.res");
const optionMjsPath = path.join(repoRoot, "src/option/Relude_Option_Base.res.mjs");
const smtPath = path.join(__dirname, "option_get_or_throw.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractGetOrThrowRes(src) {
  const match = src.match(/let getOrThrow:[^\n]+/);
  return match ? match[0] : null;
}

function extractGetOrThrowMjs(src) {
  const match = src.match(/function getOrThrow\([\s\S]*?\n\}/);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const optionRes = fs.readFileSync(optionResPath, "utf8");
  const optionMjs = fs.readFileSync(optionMjsPath, "utf8");
  const syncIssues = [];

  if (typeof OptionBase.getOrThrow !== "function") {
    syncIssues.push("Relude_Option_Base.getOrThrow export is missing or not a function");
  }

  const resLine = extractGetOrThrowRes(optionRes);
  if (!resLine) {
    syncIssues.push("let getOrThrow not found in src/option/Relude_Option_Base.res");
  } else {
    if (resLine.includes("Option.getUnsafe")) {
      syncIssues.push("getOrThrow (.res) still calls Option.getUnsafe instead of Option.getOrThrow");
    }
    if (!resLine.includes("Option.getOrThrow(o)")) {
      syncIssues.push(
        `expected Option.getOrThrow(o) in src/option/Relude_Option_Base.res, found: ${resLine}`
      );
    }
  }

  const mjsBody = extractGetOrThrowMjs(optionMjs);
  if (!mjsBody) {
    syncIssues.push("function getOrThrow not found in src/option/Relude_Option_Base.res.mjs");
  } else {
    if (mjsBody.includes("return o;")) {
      syncIssues.push("getOrThrow (.res.mjs) still uses unsafe identity `return o;`");
    }
    if (!mjsBody.includes("Stdlib_Option.getOrThrow")) {
      syncIssues.push(
        `expected Stdlib_Option.getOrThrow in src/option/Relude_Option_Base.res.mjs, found: ${mjsBody}`
      );
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/option/Relude_Option_Base.{res,res.mjs} getOrThrow delegates to Option.getOrThrow / Stdlib_Option.getOrThrow with zero Option.getUnsafe calls"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Option.getOrThrow Model Checks ===");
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
    none_must_throw:
      "sat — counterexample: getOrThrow(None) does not throw and silently returns undefined",
    some_unboxed_returns_value:
      "sat — counterexample: unboxed Some(v) failed to return exact v without throwing",
    some_nested_boxed_unboxes_value:
      "sat — counterexample: nested boxed Some(v) (e.g. Some(None)) returned unboxed/corrupted sentinel instead of v",
    no_silent_undefined_leak:
      "sat — counterexample: is_some=false silently leaks undefined as `'a` (type unsoundness)",
    get_unsafe_vs_get_or_throw_divergence:
      "sat — unexpected counterexample in getUnsafe vs getOrThrow divergence proof",
  };

  const passDetails = {
    none_must_throw:
      "unsat (PROVED: getOrThrow(None) always throws and never returns undefined)",
    some_unboxed_returns_value:
      "unsat (PROVED for all symbolic unboxed Some(v): returns exact v without throwing)",
    some_nested_boxed_unboxes_value:
      "unsat (PROVED for all symbolic nested boxed Some(v): unboxes via valFromOption and returns exact v)",
    no_silent_undefined_leak:
      "unsat (PROVED for all option states: getOrThrow never silently leaks undefined as `'a`)",
    get_unsafe_vs_get_or_throw_divergence:
      "unsat (PROVED: Option.getUnsafe silently leaks undefined on None and fails to unbox nested Some, whereas Option.getOrThrow throws on None and unboxes nested Some)",
  };

  const expectedChecks = [
    "none_must_throw",
    "some_unboxed_returns_value",
    "some_nested_boxed_unboxes_value",
    "no_silent_undefined_leak",
    "get_unsafe_vs_get_or_throw_divergence",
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
// 3. Real-code runtime checks against compiled src/option/Relude_Option_Base.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// 3.1 real_compiled_uses_stdlib_getOrThrow
{
  const optionMjs = fs.readFileSync(optionMjsPath, "utf8");
  const mjsBody = extractGetOrThrowMjs(optionMjs);
  const issues = [];

  if (!mjsBody) {
    issues.push("function getOrThrow not found in src/option/Relude_Option_Base.res.mjs");
  } else {
    if (!mjsBody.includes("Stdlib_Option.getOrThrow")) {
      issues.push("compiled getOrThrow does not delegate to Stdlib_Option.getOrThrow");
    }
    if (mjsBody.includes("return o;")) {
      issues.push("compiled getOrThrow still uses unsafe identity `return o;`");
    }
  }

  record(
    "real",
    "real_compiled_uses_stdlib_getOrThrow",
    issues.length === 0,
    issues.length === 0
      ? "compiled getOrThrow in src/option/Relude_Option_Base.res.mjs delegates to Stdlib_Option.getOrThrow"
      : issues.join("; ")
  );
}

// 3.2 real_some_returns_inner_value
{
  const issues = [];
  const obj = { a: 1 };
  const cases = [
    ["Some(42)", 42, 42],
    ["Some(0)", 0, 0],
    ['Some("")', "", ""],
    ["Some(false)", false, false],
    ["Some({a:1})", obj, obj],
  ];

  for (const [label, input, expected] of cases) {
    try {
      const actual = OptionBase.getOrThrow(input);
      if (actual !== expected) {
        issues.push(`${label}: expected ${String(expected)}, got ${String(actual)}`);
      }
    } catch (err) {
      issues.push(`${label}: threw unexpectedly (${err})`);
    }
  }

  record(
    "real",
    "real_some_returns_inner_value",
    issues.length === 0,
    issues.length === 0
      ? "getOrThrow unwraps Some(42), Some(0), Some(\"\"), Some(false), and Some(obj) accurately without throwing"
      : issues.join("; ")
  );
}

// 3.3 real_nested_some_none_unboxes
{
  const issues = [];
  try {
    const someNone = Primitive_option.some(undefined);
    const unwrappedNone = OptionBase.getOrThrow(someNone);
    if (unwrappedNone !== undefined) {
      issues.push(
        `getOrThrow(Some(None)) expected undefined (None), got ${JSON.stringify(unwrappedNone)}`
      );
    }

    const someSome42 = Primitive_option.some(Primitive_option.some(42));
    const unwrappedSome42 = OptionBase.getOrThrow(someSome42);
    if (unwrappedSome42 !== 42) {
      issues.push(
        `getOrThrow(Some(Some(42))) expected 42 (Some(42)), got ${JSON.stringify(unwrappedSome42)}`
      );
    }
  } catch (err) {
    issues.push(`nested Some threw unexpectedly: ${err}`);
  }

  record(
    "real",
    "real_nested_some_none_unboxes",
    issues.length === 0,
    issues.length === 0
      ? "getOrThrow(Some(None)) unboxes to None (undefined) and getOrThrow(Some(Some(42))) unboxes to Some(42)"
      : issues.join("; ")
  );
}

// 3.4 real_none_throws_exception
{
  const issues = [];
  let threw = false;
  let returnedValue;
  let errorDetail = "";

  try {
    returnedValue = OptionBase.getOrThrow(undefined);
  } catch (err) {
    threw = true;
    errorDetail = err?.message ?? String(err);
  }

  if (!threw) {
    issues.push(
      `getOrThrow(None) did not throw — silently returned ${String(returnedValue)}`
    );
  }

  record(
    "real",
    "real_none_throws_exception",
    issues.length === 0,
    issues.length === 0
      ? `getOrThrow(None) threw as required (${errorDetail})`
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
