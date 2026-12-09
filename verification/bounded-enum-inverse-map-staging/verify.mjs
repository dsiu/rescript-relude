#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Extensions_BoundedEnum.inverseMap* staging.
 *
 * Sync commit: b61443b (pre-fix baseline — flat uncurried signatures rebuild lookupList / Map.Make on every call)
 * Covers:
 *   - src/extensions/Relude_Extensions_BoundedEnum.res:69-188 (compiled to src/extensions/Relude_Extensions_BoundedEnum.res.mjs:78-107)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as BoundedEnumMod from "../../src/extensions/Relude_Extensions_BoundedEnum.res.mjs";
import * as Relude_Bool from "../../src/Relude_Bool.res.mjs";
import * as Relude_Ordering from "../../src/Relude_Ordering.res.mjs";
import * as Relude_Unit from "../../src/Relude_Unit.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/extensions/Relude_Extensions_BoundedEnum.res");
const mjsPath = path.join(repoRoot, "src/extensions/Relude_Extensions_BoundedEnum.res.mjs");
const smtPath = path.join(__dirname, "bounded_enum_inverse_map_staging.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractResBinding(src, name, nextPattern) {
  const re = new RegExp(`let ${name}:[\\s\\S]*?(?=${nextPattern})`);
  const match = src.match(re);
  return match ? match[0] : null;
}

function extractMjsBinding(src, name) {
  const re = new RegExp(`let ${name} = [\\s\\S]*?(?=\\n  let |\\n  return \\{)`);
  const match = src.match(re);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");
  const syncIssues = [];

  if (typeof BoundedEnumMod.BoundedEnumExtensions !== "function") {
    syncIssues.push("BoundedEnumExtensions functor export is missing or not a function");
  }

  const eqByRes = extractResBinding(resSrc, "inverseMapEqBy", "\\n\\s*@ocaml\\.doc|\\n\\s*let inverseMapEq\\b");
  if (!eqByRes) {
    syncIssues.push("inverseMapEqBy not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!/\(\(a,\s*a\)\s*=>\s*bool,\s*E\.t\s*=>\s*a\)\s*=>\s*a\s*=>\s*option<E\.t>/.test(eqByRes)) {
      syncIssues.push("inverseMapEqBy (.res) does not have staged signature `((a, a) => bool, E.t => a) => a => option<E.t>`");
    }
    if (/lookup\(a\)/.test(eqByRes)) {
      syncIssues.push("inverseMapEqBy (.res) invokes lookup(a) immediately instead of returning lookup");
    }
  }

  const eqRes = extractResBinding(resSrc, "inverseMapEq", "\\n\\s*@ocaml\\.doc|\\n\\s*let inverseMapOrdBy\\b");
  if (!eqRes) {
    syncIssues.push("inverseMapEq not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!/\(~eqA:\s*module\(BsBastet\.Interface\.EQ with type t = a\),\s*E\.t\s*=>\s*a\)\s*=>\s*a\s*=>\s*option<E\.t>/.test(eqRes)) {
      syncIssues.push("inverseMapEq (.res) does not have staged signature `(~eqA: ..., E.t => a) => a => option<E.t>`");
    }
  }

  const ordByRes = extractResBinding(resSrc, "inverseMapOrdBy", "\\n\\s*@ocaml\\.doc|\\n\\s*let inverseMapOrd\\b");
  if (!ordByRes) {
    syncIssues.push("inverseMapOrdBy not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!/\(\(a,\s*a\)\s*=>\s*BsBastet\.Interface\.ordering,\s*E\.t\s*=>\s*a\)\s*=>\s*a\s*=>\s*option<E\.t>/.test(ordByRes)) {
      syncIssues.push("inverseMapOrdBy (.res) does not have staged signature `((a, a) => ordering, E.t => a) => a => option<E.t>`");
    }
    if (/a->lookup|lookup\(a\)/.test(ordByRes)) {
      syncIssues.push("inverseMapOrdBy (.res) invokes lookup immediately instead of returning lookup");
    }
  }

  const ordRes = extractResBinding(resSrc, "inverseMapOrd", "\\n\\s*@ocaml\\.doc|\\n\\s*let inverseMapString\\b");
  if (!ordRes) {
    syncIssues.push("inverseMapOrd not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!/\(~ordA:\s*module\(BsBastet\.Interface\.ORD with type t = a\),\s*E\.t\s*=>\s*a\)\s*=>\s*a\s*=>\s*option<E\.t>/.test(ordRes)) {
      syncIssues.push("inverseMapOrd (.res) does not have staged signature `(~ordA: ..., E.t => a) => a => option<E.t>`");
    }
  }

  const strRes = extractResBinding(resSrc, "inverseMapString", "\\n\\}");
  if (!strRes) {
    syncIssues.push("inverseMapString not found in src/extensions/Relude_Extensions_BoundedEnum.res");
  } else {
    if (!/\(E\.t\s*=>\s*string\)\s*=>\s*string\s*=>\s*option<E\.t>/.test(strRes)) {
      syncIssues.push("inverseMapString (.res) does not have staged signature `(E.t => string) => string => option<E.t>`");
    }
  }

  const eqByMjs = extractMjsBinding(mjsSrc, "inverseMapEqBy");
  if (!eqByMjs || !/^let inverseMapEqBy = \(eqA, eToA\) => \{/.test(eqByMjs) || !/return a =>/.test(eqByMjs)) {
    syncIssues.push("inverseMapEqBy (.res.mjs) is not a 2-arg staged function returning `a => ...`");
  }

  const eqMjs = extractMjsBinding(mjsSrc, "inverseMapEq");
  if (!eqMjs || !/^let inverseMapEq = \(eqA, eToA\) =>/.test(eqMjs)) {
    syncIssues.push("inverseMapEq (.res.mjs) is not a 2-arg staged function");
  }

  const ordByMjs = extractMjsBinding(mjsSrc, "inverseMapOrdBy");
  if (!ordByMjs || !/^let inverseMapOrdBy = \(compareA, eToA\) => \{/.test(ordByMjs) || !/return a =>/.test(ordByMjs)) {
    syncIssues.push("inverseMapOrdBy (.res.mjs) is not a 2-arg staged function returning `a => ...`");
  }

  const ordMjs = extractMjsBinding(mjsSrc, "inverseMapOrd");
  if (!ordMjs || !/^let inverseMapOrd = \(ordA, eToA\) =>/.test(ordMjs)) {
    syncIssues.push("inverseMapOrd (.res.mjs) is not a 2-arg staged function");
  }

  const strMjs = extractMjsBinding(mjsSrc, "inverseMapString");
  if (!strMjs || !/^let inverseMapString = eToString =>/.test(strMjs)) {
    syncIssues.push("inverseMapString (.res.mjs) is not a 1-arg staged function");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "all 5 inverseMap* functions in .res and .res.mjs are staged to build lookup structures once and return lookup closures"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 InverseMap Staging Model Checks ===");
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
    eq_staging_single_enumeration:
      "sat — counterexample: flat inverseMapEqBy/Eq rebuilds lookupList and re-evaluates eToA on every lookup",
    ord_staging_single_map_build:
      "sat — counterexample: flat inverseMapOrdBy/Ord/String re-runs Map.Make and rebuilds lookupMap on every lookup",
    staging_zero_lookup_cost_invariant:
      "sat — counterexample: lookup invocation adds N eToA evaluations and 1 structure rebuild instead of 0",
    staging_strictly_beats_rebuild:
      "sat — counterexample: 2 lookups incur 2*N eToA evaluations (no staging amortization)",
    independent_handles_isolated:
      "sat — counterexample: lookups on independent handles trigger repeated enumeration/rebuilds",
    lookup_result_semantics_preserved:
      "sat — counterexample: lookup result disagreed with injective mapping",
  };

  const passDetails = {
    eq_staging_single_enumeration:
      "unsat (PROVED for all N >= 1: eq staging evaluates eToA exactly N times and builds lookupList once across 3 lookups)",
    ord_staging_single_map_build:
      "unsat (PROVED for all N >= 1: ord/string staging instantiates Map.Make once and evaluates eToA N times across 3 lookups)",
    staging_zero_lookup_cost_invariant:
      "unsat (PROVED for all N >= 1: each lookup incurs 0 eToA evaluations and 0 structure rebuilds)",
    staging_strictly_beats_rebuild:
      "unsat (PROVED for all N >= 1: 2 lookups cost N < 2*N eToA evaluations)",
    independent_handles_isolated:
      "unsat (PROVED for all N1, N2 >= 1: independent handles stage once each with 0 cross-handle or per-lookup rebuilds)",
    lookup_result_semantics_preserved:
      "unsat (PROVED for all distinct elements/keys: hits return Some(e) and misses return None)",
  };

  const expectedChecks = [
    "eq_staging_single_enumeration",
    "ord_staging_single_map_build",
    "staging_zero_lookup_cost_invariant",
    "staging_strictly_beats_rebuild",
    "independent_handles_isolated",
    "lookup_result_semantics_preserved",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, passDetails[name]);
    } else if (verdict === "sat") {
      record("z3", `z3:${name}`, false, counterexamples[name] ?? "sat (counterexample exists)");
    } else {
      record("z3", `z3:${name}`, false, `unexpected Z3 output: ${verdict}`);
    }
  }
}

// ============================================================================
// 3. Real-code runtime checks against compiled .res.mjs modules
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

const MONTHS = [
  "Jan", "Feb", "Mar", "Apr", "May", "Jun",
  "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
];

function makeMonthBoundedEnum() {
  let succCalls = 0;
  const compare = (a, b) => (a < b ? "less_than" : a > b ? "greater_than" : "equal_to");
  const mod = {
    eq: (a, b) => a === b,
    compare,
    top: 11,
    bottom: 0,
    cardinality: 12,
    fromEnum: (x) => x,
    toEnum: (i) => (i >= 0 && i < 12 ? i : undefined),
    succ: (x) => {
      succCalls++;
      return x >= 0 && x < 11 ? x + 1 : undefined;
    },
    pred: (x) => (x > 0 && x < 12 ? x - 1 : undefined),
  };
  return {
    ext: BoundedEnumMod.BoundedEnumExtensions(mod),
    getSuccCalls: () => succCalls,
    resetSuccCalls: () => { succCalls = 0; },
  };
}

const stringEq = (a, b) => a === b;
const stringCompare = (a, b) => (a < b ? "less_than" : a > b ? "greater_than" : "equal_to");
const StringEqMod = { eq: stringEq };
const StringOrdMod = { eq: stringEq, compare: stringCompare };

function verifyAllMonthLookups(label, lookupFn, issues) {
  for (let i = 0; i < MONTHS.length; i++) {
    const res = lookupFn(MONTHS[i]);
    if (res !== i) {
      issues.push(`${label}(${JSON.stringify(MONTHS[i])}) expected ${i}, got ${JSON.stringify(res)}`);
    }
  }
  for (const miss of ["", "jan", "dec", "Invalid", "Foo"]) {
    const res = lookupFn(miss);
    if (res !== undefined) {
      issues.push(`${label}(${JSON.stringify(miss)}) expected undefined, got ${JSON.stringify(res)}`);
    }
  }
}

// 3.1 real_inverseMapEqBy_and_Eq_staged
{
  const issues = [];
  const { ext, getSuccCalls, resetSuccCalls } = makeMonthBoundedEnum();

  for (const [label, create] of [
    ["inverseMapEqBy", (show) => ext.inverseMapEqBy(stringEq, show)],
    ["inverseMapEq", (show) => ext.inverseMapEq(StringEqMod, show)],
  ]) {
    let showCalls = 0;
    resetSuccCalls();
    const lookup = create((m) => {
      showCalls++;
      return MONTHS[m];
    });
    if (typeof lookup !== "function") {
      issues.push(`${label} expected to return a function, got ${typeof lookup}`);
      continue;
    }
    if (showCalls !== 12) {
      issues.push(`${label} expected 12 eToA calls on staging, got ${showCalls}`);
    }
    const succAfterStage = getSuccCalls();
    if (succAfterStage !== 12) {
      issues.push(`${label} expected 12 succ calls on staging, got ${succAfterStage}`);
    }
    verifyAllMonthLookups(label, lookup, issues);
    if (showCalls !== 12) {
      issues.push(`${label} re-invoked eToA during lookups (total ${showCalls}, expected 12)`);
    }
    if (getSuccCalls() !== succAfterStage) {
      issues.push(`${label} re-enumerated enum via succ during lookups (total ${getSuccCalls()}, expected ${succAfterStage})`);
    }
  }

  record(
    "real",
    "real_inverseMapEqBy_and_Eq_staged",
    issues.length === 0,
    issues.length === 0
      ? "inverseMapEqBy and inverseMapEq each enumerate 12 months once at staging and perform 0 eToA/succ calls across 17 lookups"
      : issues.join("; ")
  );
}

// 3.2 real_inverseMapOrdBy_Ord_String_staged
{
  const issues = [];
  const { ext, getSuccCalls, resetSuccCalls } = makeMonthBoundedEnum();

  for (const [label, create] of [
    ["inverseMapOrdBy", (show) => ext.inverseMapOrdBy(stringCompare, show)],
    ["inverseMapOrd", (show) => ext.inverseMapOrd(StringOrdMod, show)],
    ["inverseMapString", (show) => ext.inverseMapString(show)],
  ]) {
    let showCalls = 0;
    resetSuccCalls();
    const lookup = create((m) => {
      showCalls++;
      return MONTHS[m];
    });
    if (typeof lookup !== "function") {
      issues.push(`${label} expected to return a function, got ${typeof lookup}`);
      continue;
    }
    if (showCalls !== 12) {
      issues.push(`${label} expected 12 eToA calls on staging, got ${showCalls}`);
    }
    const succAfterStage = getSuccCalls();
    if (succAfterStage !== 12) {
      issues.push(`${label} expected 12 succ calls on staging, got ${succAfterStage}`);
    }
    verifyAllMonthLookups(label, lookup, issues);
    if (showCalls !== 12) {
      issues.push(`${label} re-invoked eToA during lookups (total ${showCalls}, expected 12)`);
    }
    if (getSuccCalls() !== succAfterStage) {
      issues.push(`${label} re-enumerated enum via succ during lookups (total ${getSuccCalls()}, expected ${succAfterStage})`);
    }
  }

  record(
    "real",
    "real_inverseMapOrdBy_Ord_String_staged",
    issues.length === 0,
    issues.length === 0
      ? "inverseMapOrdBy, inverseMapOrd, and inverseMapString each build Map once (12 eToA/succ calls) and perform 0 during 17 lookups"
      : issues.join("; ")
  );
}

// 3.3 real_independent_handles_and_inherited_modules
{
  const issues = [];
  const { ext } = makeMonthBoundedEnum();

  let upperCalls = 0;
  let lowerCalls = 0;
  const parseUpper = ext.inverseMapString((m) => {
    upperCalls++;
    return MONTHS[m].toUpperCase();
  });
  const parseLower = ext.inverseMapString((m) => {
    lowerCalls++;
    return MONTHS[m].toLowerCase();
  });

  if (typeof parseUpper !== "function" || typeof parseLower !== "function") {
    issues.push("independent inverseMapString handles did not return functions");
  } else {
    if (parseUpper("JAN") !== 0 || parseUpper("jan") !== undefined) {
      issues.push(`parseUpper isolation failed: JAN=${parseUpper("JAN")}, jan=${parseUpper("jan")}`);
    }
    if (parseLower("jan") !== 0 || parseLower("JAN") !== undefined) {
      issues.push(`parseLower isolation failed: jan=${parseLower("jan")}, JAN=${parseLower("JAN")}`);
    }
    if (upperCalls !== 12 || lowerCalls !== 12) {
      issues.push(`independent handles expected 12 calls each, got upper=${upperCalls}, lower=${lowerCalls}`);
    }
  }

  // Verify inherited modules: Relude_Bool, Relude_Ordering, Relude_Unit
  const parseBool = Relude_Bool.inverseMapString((b) => (b ? "yes" : "no"));
  if (typeof parseBool !== "function" || parseBool("yes") !== true || parseBool("no") !== false || parseBool("maybe") !== undefined) {
    issues.push("Relude_Bool.inverseMapString failed staged lookup check");
  }

  const parseOrd = Relude_Ordering.inverseMapString((o) => o);
  if (
    typeof parseOrd !== "function" ||
    parseOrd("less_than") !== "less_than" ||
    parseOrd("equal_to") !== "equal_to" ||
    parseOrd("greater_than") !== "greater_than" ||
    parseOrd("other") !== undefined
  ) {
    issues.push("Relude_Ordering.inverseMapString failed staged lookup check");
  }

  const parseUnit = Relude_Unit.inverseMapString(() => "unit");
  // Verify Relude_Unit.inverseMapString returns Some(()) for "unit" and None (undefined) for "other"
  if (typeof parseUnit !== "function") {
    issues.push("Relude_Unit.inverseMapString did not return a function");
  } else {
    const unitHit = parseUnit("unit");
    const unitMiss = parseUnit("other");
    if (unitHit === undefined || unitMiss !== undefined) {
      issues.push(`Relude_Unit.inverseMapString unexpected results: hit=${JSON.stringify(unitHit)}, miss=${JSON.stringify(unitMiss)}`);
    }
  }

  record(
    "real",
    "real_independent_handles_and_inherited_modules",
    issues.length === 0,
    issues.length === 0
      ? "independent handles stay isolated with 12 calls each; Relude_Bool, Relude_Ordering, and Relude_Unit inherit staged inverseMapString"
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
