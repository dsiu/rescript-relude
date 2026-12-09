#!/usr/bin/env node
/**
 * Formal verification suite for Relude_NonEmpty.WithSequence.mkString (and showBy / show).
 *
 * Sync commit: ed2268a (fix(non-empty): omit delimiter for empty tail in Relude_NonEmpty.mkString)
 * Covers:
 *   - src/Relude_NonEmpty.res:223-230, 277-295 (compiled to src/Relude_NonEmpty.res.mjs:135-143, 491-499, 983-991)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as NonEmpty from "../../src/Relude_NonEmpty.res.mjs";
import * as ReludeInt from "../../src/Relude_Int.res.mjs";
import * as ReludeSequence from "../../src/Relude_Sequence.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const nonEmptyResPath = path.join(repoRoot, "src/Relude_NonEmpty.res");
const nonEmptyMjsPath = path.join(repoRoot, "src/Relude_NonEmpty.res.mjs");
const smtPath = path.join(__dirname, "nonempty_mkstring.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function arrayToList(arr) {
  let list = 0; // ReScript empty list
  for (let i = arr.length - 1; i >= 0; i--) {
    list = { hd: arr[i], tl: list };
  }
  return list;
}

function extractMkStringRes(src) {
  const match = src.match(/let mkString:[\s\S]*?(?=\n\s*@ocaml\.doc|\n\s*let reverse)/);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(nonEmptyResPath, "utf8");
  const mjsSrc = fs.readFileSync(nonEmptyMjsPath, "utf8");
  const syncIssues = [];

  if (typeof NonEmpty.List?.mkString !== "function") {
    syncIssues.push("Relude_NonEmpty.List.mkString export is missing or not a function");
  }
  if (typeof NonEmpty.$$Array?.mkString !== "function") {
    syncIssues.push("Relude_NonEmpty.$$Array.mkString export is missing or not a function");
  }
  if (typeof NonEmpty.WithSequence !== "function") {
    syncIssues.push("Relude_NonEmpty.WithSequence functor export is missing or not a function");
  }

  const mkStringRes = extractMkStringRes(resSrc);
  if (!mkStringRes) {
    syncIssues.push("mkString not found in src/Relude_NonEmpty.res");
  } else {
    if (!/switch\s+TailSequence\.isEmpty\(ys\)/.test(mkStringRes)) {
      syncIssues.push(
        "mkString (.res) does not dispatch on `switch TailSequence.isEmpty(ys)`"
      );
    }
    if (/==\s*""/.test(mkStringRes)) {
      syncIssues.push(
        "mkString (.res) checks empty string instead of `TailSequence.isEmpty(ys)` (breaks make(h, [\"\"]))"
      );
    }
  }

  if (!/TailSequence\.isEmpty\(/.test(mjsSrc)) {
    syncIssues.push("WithSequence.mkString (.res.mjs) does not call TailSequence.isEmpty");
  }
  if (!/Relude_Sequence\.List\.isEmpty\(/.test(mjsSrc)) {
    syncIssues.push("List.mkString (.res.mjs) does not call Relude_Sequence.List.isEmpty");
  }
  if (!/Relude_Sequence\.\$\$Array\.isEmpty\(/.test(mjsSrc)) {
    syncIssues.push("Array.mkString (.res.mjs) does not call Relude_Sequence.$$Array.isEmpty");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_NonEmpty.{res,res.mjs} mkString dispatches on TailSequence.isEmpty(ys) in WithSequence, List, and Array"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 NonEmpty.mkString Model Checks ===");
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
    singleton_no_trailing_delimiter:
      "sat — counterexample: singleton NonEmpty(h, empty) appends trailing delim (h ++ delim != h for non-empty delim)",
    two_element_and_empty_tail_element:
      "sat — counterexample: 2-element NonEmpty (including make(h, [\"\"])) disagrees with h ++ delim ++ t1",
    multi_element_equivalence:
      "sat — counterexample: multi-element NonEmpty disagrees with joining head :: tail with delim",
    empty_strings_and_empty_delimiter_edges:
      "sat — counterexample: one(\"\") with non-empty delim returns delim instead of \"\"",
    show_by_formatting:
      "sat — counterexample: singleton showBy produces \"[!\" ++ s1 ++ \", !]\" instead of \"[!\" ++ s1 ++ \"!]\"",
  };

  const passDetails = {
    singleton_no_trailing_delimiter:
      "unsat (PROVED for all strings h, delim: mkString(delim, one(h)) == h)",
    two_element_and_empty_tail_element:
      "unsat (PROVED for all strings h, t1, delim: make(h, [t1]) == h ++ delim ++ t1, including t1 == \"\")",
    multi_element_equivalence:
      "unsat (PROVED for all strings h, t1..t3, tail_str, delim: 3-elem, 4-elem, and general non-empty tail join match spec)",
    empty_strings_and_empty_delimiter_edges:
      "unsat (PROVED for all strings h, t1, delim: one(\"\") == \"\", make(\"\", [\"\"]) == delim, empty delim, length preservation)",
    show_by_formatting:
      "unsat (PROVED for all shown strings s1..s3: singleton \"[!s1!]\" and multi-element \"[!s1, s2, ...]\" formatting)",
  };

  const expectedChecks = [
    "singleton_no_trailing_delimiter",
    "two_element_and_empty_tail_element",
    "multi_element_equivalence",
    "empty_strings_and_empty_delimiter_edges",
    "show_by_formatting",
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
// 3. Real-code runtime checks against compiled src/Relude_NonEmpty.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// 3.1 real_list_mkstring_singleton_and_multi
{
  const issues = [];
  const cases = [
    ["singleton comma", ",", NonEmpty.List.one("a"), "a"],
    ["singleton empty head", ",", NonEmpty.List.one(""), ""],
    ["singleton empty delim", "", NonEmpty.List.one("a"), "a"],
    ["singleton multi-char delim", " :: ", NonEmpty.List.one("solo"), "solo"],
    ["two elements", ",", NonEmpty.List.make("a", arrayToList(["b"])), "a,b"],
    ["three elements", ", ", NonEmpty.List.make("a", arrayToList(["b", "c"])), "a, b, c"],
    ["three elements empty delim", "", NonEmpty.List.make("a", arrayToList(["b", "c"])), "abc"],
  ];

  for (const [label, delim, input, expected] of cases) {
    const actual = NonEmpty.List.mkString(delim, input);
    if (actual !== expected) {
      issues.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
    }
  }

  record(
    "real",
    "real_list_mkstring_singleton_and_multi",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} NonEmpty.List.mkString singleton & multi-element cases matched`
      : issues.join("; ")
  );
}

// 3.2 real_array_mkstring_singleton_and_multi
{
  const issues = [];
  const cases = [
    ["singleton comma", ",", NonEmpty.$$Array.one("a"), "a"],
    ["singleton empty head", ",", NonEmpty.$$Array.one(""), ""],
    ["singleton empty delim", "", NonEmpty.$$Array.one("a"), "a"],
    ["singleton multi-char delim", " :: ", NonEmpty.$$Array.one("solo"), "solo"],
    ["two elements", ",", NonEmpty.$$Array.make("a", ["b"]), "a,b"],
    ["three elements", ", ", NonEmpty.$$Array.make("a", ["b", "c"]), "a, b, c"],
    ["three elements empty delim", "", NonEmpty.$$Array.make("a", ["b", "c"]), "abc"],
  ];

  for (const [label, delim, input, expected] of cases) {
    const actual = NonEmpty.$$Array.mkString(delim, input);
    if (actual !== expected) {
      issues.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
    }
  }

  record(
    "real",
    "real_array_mkstring_singleton_and_multi",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} NonEmpty.$$Array.mkString singleton & multi-element cases matched`
      : issues.join("; ")
  );
}

// 3.3 real_empty_string_tail_elements
{
  const issues = [];
  const cases = [
    ["List make(\"a\", [\"\"])", ",", NonEmpty.List.mkString(",", NonEmpty.List.make("a", arrayToList([""]))), "a,"],
    ["List make(\"\", [\"\"])", ",", NonEmpty.List.mkString(",", NonEmpty.List.make("", arrayToList([""]))), ","],
    ["List make(\"\", [\"\", \"\"])", ",", NonEmpty.List.mkString(",", NonEmpty.List.make("", arrayToList(["", ""]))), ",,"],
    ["List make(\"\", [\"b\"])", ",", NonEmpty.List.mkString(",", NonEmpty.List.make("", arrayToList(["b"]))), ",b"],
    ["Array make(\"a\", [\"\"])", ",", NonEmpty.$$Array.mkString(",", NonEmpty.$$Array.make("a", [""])), "a,"],
    ["Array make(\"\", [\"\"])", ",", NonEmpty.$$Array.mkString(",", NonEmpty.$$Array.make("", [""])), ","],
    ["Array make(\"\", [\"\", \"\"])", ",", NonEmpty.$$Array.mkString(",", NonEmpty.$$Array.make("", ["", ""])), ",,"],
    ["Array make(\"\", [\"b\"])", ",", NonEmpty.$$Array.mkString(",", NonEmpty.$$Array.make("", ["b"])), ",b"],
  ];

  for (const [label, _delim, actual, expected] of cases) {
    if (actual !== expected) {
      issues.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
    }
  }

  record(
    "real",
    "real_empty_string_tail_elements",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} empty-string tail-element cases preserved delimiters (TailSequence.isEmpty check)`
      : issues.join("; ")
  );
}

// 3.4 real_show_by_and_show
{
  const issues = [];
  const ListShowInt = NonEmpty.List.Show(ReludeInt.Show);
  const ArrayShowInt = NonEmpty.$$Array.Show(ReludeInt.Show);
  const id = (x) => x;

  const cases = [
    ["List.showBy singleton int", NonEmpty.List.showBy((n) => String(n), NonEmpty.List.one(1)), "[!1!]"],
    ["List.show singleton int", NonEmpty.List.show(ReludeInt.Show, NonEmpty.List.one(1)), "[!1!]"],
    ["List.Show.show singleton int", ListShowInt.show(NonEmpty.List.one(1)), "[!1!]"],
    ["List.showBy singleton empty str", NonEmpty.List.showBy(id, NonEmpty.List.one("")), "[!!]"],
    ["List.showBy make(\"\", [\"\"])", NonEmpty.List.showBy(id, NonEmpty.List.make("", arrayToList([""]))), "[!, !]"],
    ["List.show multi int", NonEmpty.List.show(ReludeInt.Show, NonEmpty.List.make(1, arrayToList([2, 3]))), "[!1, 2, 3!]"],
    ["Array.showBy singleton int", NonEmpty.$$Array.showBy((n) => String(n), NonEmpty.$$Array.one(1)), "[!1!]"],
    ["Array.show singleton int", NonEmpty.$$Array.show(ReludeInt.Show, NonEmpty.$$Array.one(1)), "[!1!]"],
    ["Array.Show.show singleton int", ArrayShowInt.show(NonEmpty.$$Array.one(1)), "[!1!]"],
    ["Array.showBy singleton empty str", NonEmpty.$$Array.showBy(id, NonEmpty.$$Array.one("")), "[!!]"],
    ["Array.showBy make(\"\", [\"\"])", NonEmpty.$$Array.showBy(id, NonEmpty.$$Array.make("", [""])), "[!, !]"],
    ["Array.show multi int", NonEmpty.$$Array.show(ReludeInt.Show, NonEmpty.$$Array.make(1, [2, 3])), "[!1, 2, 3!]"],
  ];

  for (const [label, actual, expected] of cases) {
    if (actual !== expected) {
      issues.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
    }
  }

  record(
    "real",
    "real_show_by_and_show",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} showBy / show / Show.show cases matched for List and Array`
      : issues.join("; ")
  );
}

// 3.5 real_custom_with_sequence_and_join_equivalence
{
  const issues = [];
  const CustomList = NonEmpty.WithSequence(ReludeSequence.List);
  const CustomArray = NonEmpty.WithSequence(ReludeSequence.$$Array);

  const delims = ["", ",", ", ", "--"];
  const alphabet = ["", "a", ",", "foo"];
  let totalChecked = 0;

  function genTuples(len) {
    if (len === 0) return [[]];
    const sub = genTuples(len - 1);
    const out = [];
    for (const s of alphabet) {
      for (const rest of sub) {
        out.push([s, ...rest]);
      }
    }
    return out;
  }

  for (let len = 1; len <= 3; len++) {
    for (const elems of genTuples(len)) {
      const [head, ...tail] = elems;
      const neList = NonEmpty.List.make(head, arrayToList(tail));
      const neArray = NonEmpty.$$Array.make(head, tail);
      const customList = CustomList.make(head, arrayToList(tail));
      const customArray = CustomArray.make(head, tail);

      for (const delim of delims) {
        const expected = elems.join(delim);
        const variants = [
          ["List", NonEmpty.List.mkString(delim, neList)],
          ["Array", NonEmpty.$$Array.mkString(delim, neArray)],
          ["WithSequence(List)", CustomList.mkString(delim, customList)],
          ["WithSequence(Array)", CustomArray.mkString(delim, customArray)],
        ];
        for (const [kind, actual] of variants) {
          totalChecked++;
          if (actual !== expected && issues.length < 5) {
            issues.push(
              `${kind} elems=${JSON.stringify(elems)} delim=${JSON.stringify(delim)}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
            );
          }
        }
      }
    }
  }

  record(
    "real",
    "real_custom_with_sequence_and_join_equivalence",
    issues.length === 0,
    issues.length === 0
      ? `all ${totalChecked} exhaustive matrix checks (List, Array, WithSequence(List), WithSequence(Array)) matched elems.join(delim)`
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
