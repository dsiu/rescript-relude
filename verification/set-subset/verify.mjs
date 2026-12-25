#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Set.subset.
 *
 * Sync commit: eb74bfc (docs(set): fix subset docstring argument order and add unit tests)
 * Covers:
 *   - src/Relude_Set.res:137-150 (docstring + `let subset = (a, b) => Belt.Set.subset(a, b)`)
 *   - src/Relude_Set.res.mjs:64 (`let subset = Belt_Set.subset;`)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ReludeSet from "../../src/Relude_Set.res.mjs";
import * as ReludeInt from "../../src/Relude_Int.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const setResPath = path.join(repoRoot, "src/Relude_Set.res");
const setMjsPath = path.join(repoRoot, "src/Relude_Set.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractSubsetBlockRes(src) {
  const match = src.match(/@ocaml\.doc\("([\s\S]*?)"\)\s*\n(let subset:[^\n]+)/);
  return match ? { doc: match[1], def: match[2] } : null;
}

// ============================================================================
// 1. Code-to-model & docstring-contract sync checks
// ============================================================================
console.log("=== 1. Code-to-Model & Docstring Sync Checks ===");
{
  const setRes = fs.readFileSync(setResPath, "utf8");
  const setMjs = fs.readFileSync(setMjsPath, "utf8");
  const block = extractSubsetBlockRes(setRes);

  const codeSyncIssues = [];
  if (typeof ReludeSet.subset !== "function") {
    codeSyncIssues.push("Relude_Set.subset export is missing or not a function");
  }
  if (!block) {
    codeSyncIssues.push("documented `let subset` definition not found in src/Relude_Set.res");
  } else if (!block.def.includes("(a, b) => Belt.Set.subset(a, b)")) {
    codeSyncIssues.push(
      `expected \`(a, b) => Belt.Set.subset(a, b)\` in src/Relude_Set.res, found: ${block.def}`
    );
  }
  if (!/let subset = Belt_Set\.subset;/.test(setMjs)) {
    codeSyncIssues.push("expected `let subset = Belt_Set.subset;` in src/Relude_Set.res.mjs");
  }

  record(
    "sync",
    "code_to_model_sync",
    codeSyncIssues.length === 0,
    codeSyncIssues.length === 0
      ? "src/Relude_Set.{res,res.mjs} subset delegates directly to Belt.Set.subset(a, b) (a <= b)"
      : codeSyncIssues.join("; ")
  );

  const docSyncIssues = [];
  if (!block) {
    docSyncIssues.push("@ocaml.doc block for subset not found in src/Relude_Set.res");
  } else {
    const doc = block.doc;
    if (/if \[s2\] is a subset of \[s1\]/.test(doc)) {
      docSyncIssues.push(
        "docstring in src/Relude_Set.res is inverted: claims [s2] is a subset of [s1] instead of [s1] is a subset of [s2]"
      );
    }
    if (!/\[subset\(s1, s2\)\][^\n]*\[true\][^\n]*\[s1\] is a subset of \[s2\]/.test(doc)) {
      docSyncIssues.push(
        "docstring must state that [subset(s1, s2)] returns [true] if [s1] is a subset of [s2]"
      );
    }
    if (!/\{\[[\s\S]*subset\([\s\S]*== true[\s\S]*subset\([\s\S]*== false[\s\S]*\]\}/.test(doc)) {
      docSyncIssues.push(
        "docstring should include {[ ... ]} examples demonstrating both true (s1 <= s2) and false (s2 <= s1) argument order"
      );
    }
  }

  record(
    "sync",
    "docstring_contract_sync",
    docSyncIssues.length === 0,
    docSyncIssues.length === 0
      ? "src/Relude_Set.res @ocaml.doc accurately documents s1 <= s2 with both true/false examples"
      : docSyncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Set.subset Model Checks ===");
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
    reflexivity: "sat — counterexample: impl_subset(a, a) is false",
    antisymmetry: "sat — counterexample: impl_subset(a, b) /\\ impl_subset(b, a) disagrees with a = b",
    transitivity: "sat — counterexample: impl_subset(a, b) /\\ impl_subset(b, c) but not impl_subset(a, c)",
    empty_set_bottom: "sat — counterexample: empty set is not the unique bottom element",
    algebraic_characterizations:
      "sat — counterexample: impl_subset disagrees with diff/intersect/union characterizations",
    argument_order_non_commutative:
      "sat — counterexample: strict subset failed non-commutativity or agreed with inverted_subset",
    doc_contract_matches_impl:
      "sat — counterexample: documented contract (s2 <= s1) disagrees with implementation (s1 <= s2), e.g., s1 = {}, s2 = {1}",
  };

  const passDetails = {
    reflexivity: "unsat (PROVED for all 2^64 sets: subset(a, a) == true)",
    antisymmetry: "unsat (PROVED for all 2^64 sets: subset(a, b) && subset(b, a) <=> a == b)",
    transitivity: "unsat (PROVED for all 2^64 sets: subset(a, b) && subset(b, c) => subset(a, c))",
    empty_set_bottom:
      "unsat (PROVED for all 2^64 sets: subset(empty, a) == true and subset(a, empty) <=> a == empty)",
    algebraic_characterizations:
      "unsat (PROVED for all 2^64 sets: subset(a, b) <=> diff(a, b) == empty <=> intersect(a, b) == a <=> union(a, b) == b)",
    argument_order_non_commutative:
      "unsat (PROVED for all strict subset pairs a < b: subset(b, a) == false and impl_subset != inverted_subset)",
    doc_contract_matches_impl:
      "unsat (PROVED for all 2^64 set pairs: documented contract matches Belt.Set.subset(s1, s2) <=> s1 <= s2)",
  };

  const expectedChecks = [
    "reflexivity",
    "antisymmetry",
    "transitivity",
    "empty_set_bottom",
    "algebraic_characterizations",
    "argument_order_non_commutative",
    "doc_contract_matches_impl",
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
// 3. Real-code runtime checks against compiled src/Relude_Set.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

const IntSet = ReludeSet.WithOrd(ReludeInt.Ord);

function setFromMask(mask) {
  const elems = [];
  for (let bit = 0; bit < 4; bit++) {
    if ((mask & (1 << bit)) !== 0) {
      elems.push(bit + 1);
    }
  }
  return IntSet.fromArray(elems);
}

// 3.1 real_preorder_and_empty_laws (exhaustive over all 16 subsets of {1,2,3,4})
{
  const sets = Array.from({ length: 16 }, (_, mask) => setFromMask(mask));
  const issues = [];

  for (let i = 0; i < 16; i++) {
    if (!IntSet.subset(sets[i], sets[i])) {
      issues.push(`reflexivity failed for mask ${i}`);
    }
    if (!IntSet.subset(IntSet.empty, sets[i])) {
      issues.push(`empty <= mask ${i} failed`);
    }
    if (IntSet.subset(sets[i], IntSet.empty) !== (i === 0)) {
      issues.push(`mask ${i} <= empty failed`);
    }
    for (let j = 0; j < 16; j++) {
      const expected = (i & ~j) === 0;
      const actualWithOrd = IntSet.subset(sets[i], sets[j]);
      const actualTop = ReludeSet.subset(sets[i], sets[j]);
      if (actualWithOrd !== expected || actualTop !== expected) {
        issues.push(
          `mask ${i} <= mask ${j}: expected ${expected}, got WithOrd=${actualWithOrd}, top=${actualTop}`
        );
      }
      const antisym = IntSet.subset(sets[i], sets[j]) && IntSet.subset(sets[j], sets[i]);
      if (antisym !== IntSet.eq(sets[i], sets[j])) {
        issues.push(`antisymmetry failed for (${i}, ${j})`);
      }
      const diffEmpty = IntSet.isEmpty(IntSet.diff(sets[i], sets[j]));
      const interEq = IntSet.eq(IntSet.intersect(sets[i], sets[j]), sets[i]);
      const unionEq = IntSet.eq(IntSet.union(sets[i], sets[j]), sets[j]);
      if (actualWithOrd !== diffEmpty || actualWithOrd !== interEq || actualWithOrd !== unionEq) {
        issues.push(`algebraic characterization failed for (${i}, ${j})`);
      }
      for (let k = 0; k < 16; k++) {
        if (IntSet.subset(sets[i], sets[j]) && IntSet.subset(sets[j], sets[k])) {
          if (!IntSet.subset(sets[i], sets[k])) {
            issues.push(`transitivity failed for (${i}, ${j}, ${k})`);
          }
        }
      }
    }
  }

  record(
    "real",
    "real_preorder_and_empty_laws",
    issues.length === 0,
    issues.length === 0
      ? "exhaustive 16-set / 256-pair / 4096-triple check passed for reflexivity, antisymmetry, transitivity, empty-set bottom, and diff/intersect/union laws"
      : issues.slice(0, 5).join("; ")
  );
}

// 3.2 real_argument_order_and_overlap_cases
{
  const empty = IntSet.empty;
  const s12 = IntSet.fromArray([1, 2]);
  const s123 = IntSet.fromArray([1, 2, 3]);
  const s23 = IntSet.fromArray([2, 3]);
  const s34 = IntSet.fromArray([3, 4]);

  const cases = [
    ["empty <= empty", empty, empty, true],
    ["empty <= {1,2}", empty, s12, true],
    ["{1,2} <= empty", s12, empty, false],
    ["{1,2} <= {1,2}", s12, IntSet.fromArray([2, 1]), true],
    ["{1,2} <= {1,2,3} (strict subset)", s12, s123, true],
    ["{1,2,3} <= {1,2} (strict superset)", s123, s12, false],
    ["{1,2} <= {3,4} (disjoint)", s12, s34, false],
    ["{1,2} <= {2,3} (partial overlap)", s12, s23, false],
  ];

  const issues = [];
  for (const [label, a, b, expected] of cases) {
    const actual = IntSet.subset(a, b);
    const actualTop = ReludeSet.subset(a, b);
    if (actual !== expected || actualTop !== expected) {
      issues.push(`${label}: expected ${expected}, got WithOrd=${actual}, top=${actualTop}`);
    }
  }

  record(
    "real",
    "real_argument_order_and_overlap_cases",
    issues.length === 0,
    issues.length === 0
      ? "all 8 argument-order, strict subset/superset, empty, equal, disjoint, and partial-overlap cases passed"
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
