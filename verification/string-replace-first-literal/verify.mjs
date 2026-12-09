#!/usr/bin/env node
/**
 * Formal verification suite for Relude_String.replaceFirst literal substitution.
 *
 * Sync commit: 3f0f991 (fix(string): treat replaceWith literally in replaceFirst)
 * Covers:
 *   - src/Relude_String.res:683-688 (compiled to src/Relude_String.res.mjs:304-311)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ReludeString from "../../src/Relude_String.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const stringResPath = path.join(repoRoot, "src/Relude_String.res");
const stringMjsPath = path.join(repoRoot, "src/Relude_String.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractReplaceFirstRes(src) {
  const match = src.match(/let replaceFirst\b[\s\S]*?(?=\n@ocaml\.doc|\nlet replaceEach)/);
  return match ? match[0] : null;
}

function extractReplaceFirstMjs(src) {
  const match = src.match(/function replaceFirst\([\s\S]*?\n\}/);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(stringResPath, "utf8");
  const mjsSrc = fs.readFileSync(stringMjsPath, "utf8");
  const syncIssues = [];

  if (typeof ReludeString.replaceFirst !== "function") {
    syncIssues.push("Relude_String.replaceFirst export is missing or not a function");
  }
  if (typeof ReludeString.replaceEach !== "function") {
    syncIssues.push("Relude_String.replaceEach export is missing or not a function");
  }
  if (typeof ReludeString.removeFirst !== "function") {
    syncIssues.push("Relude_String.removeFirst export is missing or not a function");
  }

  const resFn = extractReplaceFirstRes(resSrc);
  if (!resFn) {
    syncIssues.push("replaceFirst not found in src/Relude_String.res");
  } else {
    if (/String\.replace\s*\(/.test(resFn)) {
      syncIssues.push(
        "replaceFirst (.res) still calls String.replace (JS String.prototype.replace expands $ patterns)"
      );
    }
    if (!/switch\s+indexOf\(~search,\s*input\)/.test(resFn)) {
      syncIssues.push("replaceFirst (.res) does not dispatch on `switch indexOf(~search, input)`");
    }
    if (!/slice\(0,/.test(resFn) || !/sliceToEnd\(/.test(resFn)) {
      syncIssues.push("replaceFirst (.res) does not slice prefix/suffix around matched index");
    }
  }

  const mjsFn = extractReplaceFirstMjs(mjsSrc);
  if (!mjsFn) {
    syncIssues.push("function replaceFirst not found in src/Relude_String.res.mjs");
  } else {
    if (/\.replace\s*\(/.test(mjsFn)) {
      syncIssues.push(
        "replaceFirst (.res.mjs) still calls JS String.prototype.replace"
      );
    }
    if (!/indexOf\(/.test(mjsFn)) {
      syncIssues.push("replaceFirst (.res.mjs) does not call indexOf");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_String.{res,res.mjs} replaceFirst uses indexOf + slice/sliceToEnd without JS String.prototype.replace"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 String.replaceFirst Model Checks ===");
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
    literal_first_occurrence_substitution:
      "sat — counterexample: replaceFirst expands $ patterns in replaceWith instead of literal pre ++ replaceWith ++ post",
    no_dollar_pattern_expansion:
      "sat — counterexample: $$, $&, $`, or $' in replaceWith is silently expanded by JS String.prototype.replace",
    empty_search_prepends_literally:
      "sat — counterexample: replaceFirst(\"\", \"$$\", input) expands $$ instead of prepending replaceWith literally",
    no_match_returns_input_unchanged:
      "sat — counterexample: replaceFirst modified input when search was not found",
    agreement_with_replace_each_single_match:
      "sat — counterexample: replaceFirst disagrees with replaceEach on single-match input with $ in replaceWith",
    only_first_occurrence_replaced_and_length_preservation:
      "sat — counterexample: multi-occurrence replaceFirst expands $ patterns and violates length preservation",
  };

  const passDetails = {
    literal_first_occurrence_substitution:
      "unsat (PROVED for all strings pre, search, post, replaceWith: literal pre ++ replaceWith ++ post)",
    no_dollar_pattern_expansion:
      "unsat (PROVED for all strings: $$, $&, $`, $' in replaceWith are preserved literally)",
    empty_search_prepends_literally:
      "unsat (PROVED for all strings replaceWith, input: replaceFirst(\"\", replaceWith, input) == replaceWith ++ input)",
    no_match_returns_input_unchanged:
      "unsat (PROVED for all strings search, replaceWith, input: no-match returns input unchanged)",
    agreement_with_replace_each_single_match:
      "unsat (PROVED for all single-match inputs with non-empty search: replaceFirst == replaceEach)",
    only_first_occurrence_replaced_and_length_preservation:
      "unsat (PROVED for all multi-match inputs: only first occurrence replaced and exact length preservation)",
  };

  const expectedChecks = [
    "literal_first_occurrence_substitution",
    "no_dollar_pattern_expansion",
    "empty_search_prepends_literally",
    "no_match_returns_input_unchanged",
    "agreement_with_replace_each_single_match",
    "only_first_occurrence_replaced_and_length_preservation",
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
// 3. Real-code runtime checks against compiled src/Relude_String.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// 3.1 real_dollar_patterns_literal
{
  const issues = [];
  const cases = [
    ["$& pattern", "b", "$&", "abc", "a$&c"],
    ["$$ pattern", "b", "$$", "abc", "a$$c"],
    ["$$100 price", "b", "$$100", "abc", "a$$100c"],
    ["$` prefix pattern", "b", "$`", "abc", "a$`c"],
    ["$' suffix pattern", "b", "$'", "abc", "a$'c"],
    ["$1 group pattern", "b", "$1", "abc", "a$1c"],
    ["$<name> named group", "b", "$<foo>", "abc", "a$<foo>c"],
    ["combined $ patterns", "in", "$$ $& $` $'", "the rain in spain", "the ra$$ $& $` $' in spain"],
    ["repeated $$$$", "x", "$$$$", "axb", "a$$$$b"],
  ];

  for (const [label, search, replaceWith, input, expected] of cases) {
    const actual = ReludeString.replaceFirst(search, replaceWith, input);
    if (actual !== expected) {
      issues.push(
        `${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_dollar_patterns_literal",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} JS $ replacement pattern cases preserved literally`
      : issues.join("; ")
  );
}

// 3.2 real_first_occurrence_only_and_no_match
{
  const issues = [];
  const cases = [
    ["docstring match", "in", "t", "the rain in spain", "the rat in spain"],
    ["docstring no match", "in", "t", "playground", "playground"],
    ["match at start", "ab", "$$", "abxab", "$$xab"],
    ["match at end", "cd", "$&", "abcd", "ab$&"],
    ["full string match", "abc", "$`", "abc", "$`"],
    ["overlapping search", "aa", "$'", "aaaa", "$'aa"],
    ["no match with $ replaceWith", "z", "$$100", "abc", "abc"],
  ];

  for (const [label, search, replaceWith, input, expected] of cases) {
    const actual = ReludeString.replaceFirst(search, replaceWith, input);
    if (actual !== expected) {
      issues.push(
        `${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_first_occurrence_only_and_no_match",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} first-occurrence and no-match cases matched`
      : issues.join("; ")
  );
}

// 3.3 real_empty_search_and_empty_inputs
{
  const issues = [];
  const cases = [
    ["empty search on non-empty", "", "X", "abc", "Xabc"],
    ["empty search with $$100", "", "$$100", "abc", "$$100abc"],
    ["empty search with $'", "", "$'", "abc", "$'abc"],
    ["empty search on empty", "", "$$", "", "$$"],
    ["empty search empty replaceWith", "", "", "abc", "abc"],
    ["non-empty search on empty", "a", "$$", "", ""],
    ["empty replaceWith (removeFirst)", "b", "", "abcb", "acb"],
  ];

  for (const [label, search, replaceWith, input, expected] of cases) {
    const actual = ReludeString.replaceFirst(search, replaceWith, input);
    if (actual !== expected) {
      issues.push(
        `${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  const removed = ReludeString.removeFirst("the ", "Paris in the the spring");
  if (removed !== "Paris in the spring") {
    issues.push(`removeFirst: expected "Paris in the spring", got ${JSON.stringify(removed)}`);
  }

  record(
    "real",
    "real_empty_search_and_empty_inputs",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length + 1} empty-search, empty-input, and removeFirst cases matched`
      : issues.join("; ")
  );
}

// 3.4 real_agreement_with_replace_each_single_match
{
  const issues = [];
  const prefixes = ["", "a", "foo ", "$$"];
  const searches = ["b", "in", "+", "$", ".*"];
  const suffixes = ["", "c", " bar", "$'"];
  const replacements = ["", "xyz", "$&", "$$", "$$100", "$`", "$'", "$1", "$$$&$`$'"];
  let totalChecked = 0;

  for (const search of searches) {
    for (const pre of prefixes) {
      if (pre.includes(search)) continue;
      for (const post of suffixes) {
        if (post.includes(search)) continue;
        // Single-match input (ensure search does not span boundary with pre/post)
        const input = pre + search + post;
        const firstIdx = input.indexOf(search);
        const lastIdx = input.lastIndexOf(search);
        if (firstIdx !== lastIdx) continue;

        for (const replaceWith of replacements) {
          totalChecked++;
          const rf = ReludeString.replaceFirst(search, replaceWith, input);
          const re = ReludeString.replaceEach(search, replaceWith, input);
          if (rf !== re && issues.length < 5) {
            issues.push(
              `search=${JSON.stringify(search)} replaceWith=${JSON.stringify(replaceWith)} input=${JSON.stringify(input)}: replaceFirst=${JSON.stringify(rf)} != replaceEach=${JSON.stringify(re)}`
            );
          }
        }
      }
    }
  }

  record(
    "real",
    "real_agreement_with_replace_each_single_match",
    issues.length === 0,
    issues.length === 0
      ? `all ${totalChecked} single-match matrix cases agreed between replaceFirst and replaceEach`
      : `${issues.join("; ")} (checked ${totalChecked})`
  );
}

// 3.5 real_special_chars_and_unicode
{
  const issues = [];
  const cases = [
    ["regex plus", "+", "$$", "a+b+c", "a$$b+c"],
    ["regex dot", ".", "$&", "a.b.c", "a$&b.c"],
    ["regex group", "(a)", "$1", "x(a)y(a)z", "x$1y(a)z"],
    ["backslash", "\\", "$$\\", "a\\b\\c", "a$$\\b\\c"],
    ["dollar search", "$", "$$", "price $5 and $10", "price $$5 and $10"],
    ["unicode Hangul", "한", "$&", "대한민국 한", "대$&민국 한"],
    ["unicode emoji", "🚀", "$$100", "a🚀b🚀c", "a$$100b🚀c"],
  ];

  for (const [label, search, replaceWith, input, expected] of cases) {
    const actual = ReludeString.replaceFirst(search, replaceWith, input);
    if (actual !== expected) {
      issues.push(
        `${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`
      );
    }
  }

  record(
    "real",
    "real_special_chars_and_unicode",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} regex-metacharacter and unicode cases matched`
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
