#!/usr/bin/env node
/**
 * Formal verification suite for Relude_SequenceZipper and Relude_TreeZipper
 * move*TimesWithClamp clamping semantics.
 *
 * Sync commit: 6ad545b (pre-fix baseline on rescript-v12)
 * Covers:
 *   - src/Relude_SequenceZipper.res:616-624 (compiled to src/Relude_SequenceZipper.res.mjs:336-343)
 *   - src/Relude_TreeZipper.res:314-317, 368-371, 429-432, 482-485
 *     (compiled to src/Relude_TreeZipper.res.mjs:189-192, 235-238, 290-293, 340-343)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";
import * as ListZipper from "../../src/Relude_ListZipper.res.mjs";
import * as ArrayZipper from "../../src/Relude_ArrayZipper.res.mjs";
import * as Tree from "../../src/Relude_Tree.res.mjs";
import * as TreeZipper from "../../src/Relude_TreeZipper.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");

const seqZipperResPath = path.join(repoRoot, "src/Relude_SequenceZipper.res");
const seqZipperMjsPath = path.join(repoRoot, "src/Relude_SequenceZipper.res.mjs");
const treeZipperResPath = path.join(repoRoot, "src/Relude_TreeZipper.res");
const treeZipperMjsPath = path.join(repoRoot, "src/Relude_TreeZipper.res.mjs");
const smtPath = path.join(__dirname, "zipper_clamp.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function arrayToList(arr) {
  let xs = 0;
  for (let i = arr.length - 1; i >= 0; i--) {
    xs = { hd: arr[i], tl: xs };
  }
  return xs;
}

function listToArray(xs) {
  const out = [];
  let cur = xs;
  while (cur !== 0) {
    out.push(cur.hd);
    cur = cur.tl;
  }
  return out;
}

function arraysEqual(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (a[i] !== b[i]) return false;
  }
  return true;
}

function runZ3File(smtFile) {
  const smtOut = execFileSync("z3", ["-smt2", smtFile], { encoding: "utf8" });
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
  return parsed;
}

function makeSampleTree() {
  // Multi-level tree with 3 levels and 4 siblings at level 1, 3 siblings at level 2:
  // "root"
  //  ├── "a"
  //  │    ├── "a1"
  //  │    │    └── "a1i"
  //  │    ├── "a2"
  //  │    └── "a3"
  //  ├── "b"
  //  │    ├── "b1"
  //  │    │    └── "b1i"
  //  │    ├── "b2"
  //  │    └── "b3"
  //  ├── "c"
  //  └── "d"
  const leaf = (v) => Tree.pure(v);
  const node = (v, kids) => Tree.make(v, arrayToList(kids));
  return node("root", [
    node("a", [node("a1", [leaf("a1i")]), leaf("a2"), leaf("a3")]),
    node("b", [node("b1", [leaf("b1i")]), leaf("b2"), leaf("b3")]),
    leaf("c"),
    leaf("d"),
  ]);
}

function treeZipperEqual(a, b) {
  return isDeepStrictEqual(a, b);
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const seqRes = fs.readFileSync(seqZipperResPath, "utf8");
  const seqMjs = fs.readFileSync(seqZipperMjsPath, "utf8");
  const treeRes = fs.readFileSync(treeZipperResPath, "utf8");
  const treeMjs = fs.readFileSync(treeZipperMjsPath, "utf8");

  const syncIssues = [];

  for (const [label, mod] of [
    ["ListZipper", ListZipper],
    ["ArrayZipper", ArrayZipper],
  ]) {
    if (typeof mod.moveLeftTimesWithClamp !== "function") {
      syncIssues.push(`${label}.moveLeftTimesWithClamp export missing`);
    }
    if (typeof mod.moveRightTimesWithClamp !== "function") {
      syncIssues.push(`${label}.moveRightTimesWithClamp export missing`);
    }
  }

  for (const fn of [
    "moveLeftTimesWithClamp",
    "moveRightTimesWithClamp",
    "moveUpTimesWithClamp",
    "moveDownTimesWithClamp",
    "moveOnceBy",
  ]) {
    if (typeof TreeZipper[fn] !== "function") {
      syncIssues.push(`TreeZipper.${fn} export missing`);
    }
  }

  // Pre-fix baseline checks: SequenceZipper delegates directly to move*Times -> getOrElseLazy(moveStart/moveEnd)
  const seqLeftRes = seqRes.match(/let moveLeftTimesWithClamp:[\s\S]*?\n\n/);
  if (!seqLeftRes || !seqLeftRes[0].includes("moveLeftTimes(times, z)->(Relude_Option.getOrElseLazy(() => moveStart(z), _))") || seqLeftRes[0].includes("times <= 0")) {
    syncIssues.push("SequenceZipper.moveLeftTimesWithClamp (.res) no longer matches pre-fix baseline (update zipper_clamp.smt2!)");
  }
  const seqRightRes = seqRes.match(/let moveRightTimesWithClamp:[\s\S]*?\n\n/);
  if (!seqRightRes || !seqRightRes[0].includes("moveRightTimes(times, z)->(Relude_Option.getOrElseLazy(() => moveEnd(z), _))") || seqRightRes[0].includes("times <= 0")) {
    syncIssues.push("SequenceZipper.moveRightTimesWithClamp (.res) no longer matches pre-fix baseline (update zipper_clamp.smt2!)");
  }

  const seqLeftMjs = seqMjs.match(/let moveLeftTimesWithClamp = [\s\S]*?\n  \};/);
  if (!seqLeftMjs || seqLeftMjs[0].includes("times <= 0")) {
    syncIssues.push("SequenceZipper.moveLeftTimesWithClamp (.res.mjs) no longer matches pre-fix baseline (update zipper_clamp.smt2!)");
  }
  const seqRightMjs = seqMjs.match(/let moveRightTimesWithClamp = [\s\S]*?\n  \};/);
  if (!seqRightMjs || seqRightMjs[0].includes("times <= 0")) {
    syncIssues.push("SequenceZipper.moveRightTimesWithClamp (.res.mjs) no longer matches pre-fix baseline (update zipper_clamp.smt2!)");
  }

  // Pre-fix baseline checks: TreeZipper delegates directly to move*Times -> getOrElseLazy(move*To*)
  for (const [fn, fallback] of [
    ["moveLeftTimesWithClamp", "moveLeftToStart"],
    ["moveRightTimesWithClamp", "moveRightToEnd"],
    ["moveUpTimesWithClamp", "moveUpToTop"],
    ["moveDownTimesWithClamp", "moveDownToBottom"],
  ]) {
    const resRe = new RegExp(`let ${fn}:[\\s\\S]*?\\n\\n`);
    const resMatch = treeRes.match(resRe);
    if (!resMatch || !resMatch[0].includes(fallback) || resMatch[0].includes("times <= 0")) {
      syncIssues.push(`TreeZipper.${fn} (.res) no longer matches pre-fix baseline (update zipper_clamp.smt2!)`);
    }
    const mjsRe = new RegExp(`function ${fn}\\([\\s\\S]*?\\n\\}`);
    const mjsMatch = treeMjs.match(mjsRe);
    if (!mjsMatch || !mjsMatch[0].includes(fallback) || mjsMatch[0].includes("times <= 0")) {
      syncIssues.push(`TreeZipper.${fn} (.res.mjs) no longer matches pre-fix baseline (update zipper_clamp.smt2!)`);
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_SequenceZipper.{res,res.mjs} and src/Relude_TreeZipper.{res,res.mjs} match modeled pre-fix baseline"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Model Checks ===");
{
  const z3Version = execFileSync("z3", ["--version"], { encoding: "utf8" }).trim();
  console.log(`Tool: ${z3Version}`);

  const parsed = runZ3File(smtPath);

  const counterexamples = {
    seq_left_clamp_non_positive:
      "sat — counterexample: times < 0 (e.g. times=-1, pos=1, len=2) returns None from moveLeftTimes and jumps to start (pos=0) instead of staying at pos=1",
    seq_left_clamp_in_bounds_and_overshoot:
      "sat — counterexample found for non-negative moveLeftTimesWithClamp",
    seq_right_clamp_non_positive:
      "sat — counterexample: times < 0 (e.g. times=-1, pos=0, len=2) returns None from moveRightTimes and jumps to end (pos=len-1) instead of staying at pos=0",
    seq_right_clamp_in_bounds_and_overshoot:
      "sat — counterexample found for non-negative moveRightTimesWithClamp",
    tree_clamp_non_positive:
      "sat — counterexample: times < 0 (e.g. times=-1, dist=1) returns None from move*Times and jumps dist steps to far boundary instead of 0 moves",
    tree_clamp_in_bounds_and_overshoot:
      "sat — counterexample found for non-negative TreeZipper move*TimesWithClamp",
  };

  const passDetails = {
    seq_left_clamp_non_positive:
      "unsat (PROVED for all len >= 1, 0 <= pos < len, times <= 0: moveLeftTimesWithClamp is a no-op)",
    seq_left_clamp_in_bounds_and_overshoot:
      "unsat (PROVED for all len >= 1, 0 <= pos < len, times >= 0: clamps cleanly to max(0, pos - times))",
    seq_right_clamp_non_positive:
      "unsat (PROVED for all len >= 1, 0 <= pos < len, times <= 0: moveRightTimesWithClamp is a no-op)",
    seq_right_clamp_in_bounds_and_overshoot:
      "unsat (PROVED for all len >= 1, 0 <= pos < len, times >= 0: clamps cleanly to min(len - 1, pos + times))",
    tree_clamp_non_positive:
      "unsat (PROVED for all dist >= 0, times <= 0: all 4 TreeZipper move*TimesWithClamp functions perform 0 moves)",
    tree_clamp_in_bounds_and_overshoot:
      "unsat (PROVED for all dist >= 0, times >= 0: all 4 TreeZipper move*TimesWithClamp functions move min(times, dist) steps)",
  };

  const checkNames = [
    "seq_left_clamp_non_positive",
    "seq_left_clamp_in_bounds_and_overshoot",
    "seq_right_clamp_non_positive",
    "seq_right_clamp_in_bounds_and_overshoot",
    "tree_clamp_non_positive",
    "tree_clamp_in_bounds_and_overshoot",
  ];

  for (const name of checkNames) {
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
// 3. Real-code checks against compiled .res.mjs modules
// ============================================================================
console.log("\n=== 3. Real-Code Checks (compiled .res.mjs) ===");

const seqZippers = [
  { label: "ListZipper", mod: ListZipper },
  { label: "ArrayZipper", mod: ArrayZipper },
];

// 3.1 real_seq_clamp_non_negative
{
  const timesList = [0, 1, 2, 3, 5, 10];
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    for (let len = 1; len <= 6; len++) {
      const items = Array.from({ length: len }, (_, i) => i);
      const zStart = mod.fromArray(items);
      for (let pos = 0; pos < len; pos++) {
        const z = mod.moveToIndexWithClamp(pos, zStart);
        for (const times of timesList) {
          // Left
          total++;
          const expectedLeft = Math.max(0, pos - times);
          const movedLeft = mod.moveLeftTimesWithClamp(times, z);
          if (
            mod.getFocus(movedLeft) !== expectedLeft ||
            !arraysEqual(mod.toArray(movedLeft), items)
          ) {
            failures++;
            if (!firstExample) {
              firstExample = `${label}.moveLeftTimesWithClamp(${times}, pos=${pos}/len=${len}) => focus ${mod.getFocus(movedLeft)} (expected ${expectedLeft})`;
            }
          }

          // Right
          total++;
          const expectedRight = Math.min(len - 1, pos + times);
          const movedRight = mod.moveRightTimesWithClamp(times, z);
          if (
            mod.getFocus(movedRight) !== expectedRight ||
            !arraysEqual(mod.toArray(movedRight), items)
          ) {
            failures++;
            if (!firstExample) {
              firstExample = `${label}.moveRightTimesWithClamp(${times}, pos=${pos}/len=${len}) => focus ${mod.getFocus(movedRight)} (expected ${expectedRight})`;
            }
          }
        }
      }
    }
  }

  record(
    "real",
    "real_seq_clamp_non_negative",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper non-negative move{Left,Right}TimesWithClamp cases clamped accurately`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.2 real_seq_clamp_negative
{
  const negTimesList = [-1, -2, -5, -100, -2147483648];
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    for (let len = 1; len <= 6; len++) {
      const items = Array.from({ length: len }, (_, i) => i);
      const zStart = mod.fromArray(items);
      for (let pos = 0; pos < len; pos++) {
        const z = mod.moveToIndexWithClamp(pos, zStart);
        for (const times of negTimesList) {
          // Left
          total++;
          const movedLeft = mod.moveLeftTimesWithClamp(times, z);
          if (
            mod.getFocus(movedLeft) !== pos ||
            !arraysEqual(mod.toArray(movedLeft), items)
          ) {
            failures++;
            if (!firstExample) {
              firstExample = `${label}.moveLeftTimesWithClamp(${times}, pos=${pos}/len=${len}) => focus ${mod.getFocus(movedLeft)} (expected unchanged ${pos})`;
            }
          }

          // Right
          total++;
          const movedRight = mod.moveRightTimesWithClamp(times, z);
          if (
            mod.getFocus(movedRight) !== pos ||
            !arraysEqual(mod.toArray(movedRight), items)
          ) {
            failures++;
            if (!firstExample) {
              firstExample = `${label}.moveRightTimesWithClamp(${times}, pos=${pos}/len=${len}) => focus ${mod.getFocus(movedRight)} (expected unchanged ${pos})`;
            }
          }
        }
      }
    }
  }

  record(
    "real",
    "real_seq_clamp_negative",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper negative move{Left,Right}TimesWithClamp cases returned zipper unchanged`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.3 real_tree_clamp_non_negative
{
  const rootZipper = TreeZipper.fromTree(makeSampleTree());
  // Focus on "b" (depth 1, left=["a"], right=["c", "d"], children=["b1"->"b1i", "b2", "b3"])
  const zB = TreeZipper.moveRightWithClamp(TreeZipper.moveDownWithClamp(rootZipper));
  // Focus on "b2" (depth 2, left=["b1"], right=["b3"], parent="b"->"root")
  const zB2 = TreeZipper.moveRightWithClamp(TreeZipper.moveDownWithClamp(zB));

  const cases = [
    // Left from "b" (dist=1: "b" -> "a")
    { label: "left(0) from b", got: TreeZipper.moveLeftTimesWithClamp(0, zB), expectedFocus: "b" },
    { label: "left(1) from b", got: TreeZipper.moveLeftTimesWithClamp(1, zB), expectedFocus: "a" },
    { label: "left(5) from b", got: TreeZipper.moveLeftTimesWithClamp(5, zB), expectedFocus: "a" },
    // Right from "b" (dist=2: "b" -> "c" -> "d")
    { label: "right(0) from b", got: TreeZipper.moveRightTimesWithClamp(0, zB), expectedFocus: "b" },
    { label: "right(1) from b", got: TreeZipper.moveRightTimesWithClamp(1, zB), expectedFocus: "c" },
    { label: "right(2) from b", got: TreeZipper.moveRightTimesWithClamp(2, zB), expectedFocus: "d" },
    { label: "right(5) from b", got: TreeZipper.moveRightTimesWithClamp(5, zB), expectedFocus: "d" },
    // Up from "b2" (dist=2: "b2" -> "b" -> "root")
    { label: "up(0) from b2", got: TreeZipper.moveUpTimesWithClamp(0, zB2), expectedFocus: "b2" },
    { label: "up(1) from b2", got: TreeZipper.moveUpTimesWithClamp(1, zB2), expectedFocus: "b" },
    { label: "up(2) from b2", got: TreeZipper.moveUpTimesWithClamp(2, zB2), expectedFocus: "root" },
    { label: "up(5) from b2", got: TreeZipper.moveUpTimesWithClamp(5, zB2), expectedFocus: "root" },
    // Down from "root" (dist=3: "root" -> "a" -> "a1" -> "a1i")
    { label: "down(0) from root", got: TreeZipper.moveDownTimesWithClamp(0, rootZipper), expectedFocus: "root" },
    { label: "down(1) from root", got: TreeZipper.moveDownTimesWithClamp(1, rootZipper), expectedFocus: "a" },
    { label: "down(2) from root", got: TreeZipper.moveDownTimesWithClamp(2, rootZipper), expectedFocus: "a1" },
    { label: "down(3) from root", got: TreeZipper.moveDownTimesWithClamp(3, rootZipper), expectedFocus: "a1i" },
    { label: "down(10) from root", got: TreeZipper.moveDownTimesWithClamp(10, rootZipper), expectedFocus: "a1i" },
  ];

  let failures = 0;
  let firstExample = null;
  for (const c of cases) {
    const focus = TreeZipper.getFocusValue(c.got);
    if (focus !== c.expectedFocus) {
      failures++;
      if (!firstExample) {
        firstExample = `${c.label} => focus=${focus} (expected ${c.expectedFocus})`;
      }
    }
  }

  record(
    "real",
    "real_tree_clamp_non_negative",
    failures === 0,
    failures === 0
      ? `${cases.length}/${cases.length} TreeZipper non-negative move{Left,Right,Up,Down}TimesWithClamp cases clamped accurately`
      : `${failures}/${cases.length} failed — e.g. ${firstExample}`
  );
}

// 3.4 real_tree_clamp_negative
{
  const rootZipper = TreeZipper.fromTree(makeSampleTree());
  // Focus on "b" has non-zero distance in ALL 4 directions:
  //   left dist=1 ("a"), right dist=2 ("c","d"), up dist=1 ("root"), down dist=2 ("b1"->"b1i")
  const zB = TreeZipper.moveRightWithClamp(TreeZipper.moveDownWithClamp(rootZipper));
  const negTimesList = [-1, -2, -5, -100, -2147483648];

  const ops = [
    { name: "moveLeftTimesWithClamp", fn: (t, z) => TreeZipper.moveLeftTimesWithClamp(t, z) },
    { name: "moveRightTimesWithClamp", fn: (t, z) => TreeZipper.moveRightTimesWithClamp(t, z) },
    { name: "moveUpTimesWithClamp", fn: (t, z) => TreeZipper.moveUpTimesWithClamp(t, z) },
    { name: "moveDownTimesWithClamp", fn: (t, z) => TreeZipper.moveDownTimesWithClamp(t, z) },
    { name: "moveOnceBy(#LeftWithClamp)", fn: (t, z) => TreeZipper.moveOnceBy({ NAME: "LeftWithClamp", VAL: t }, z) },
    { name: "moveOnceBy(#RightWithClamp)", fn: (t, z) => TreeZipper.moveOnceBy({ NAME: "RightWithClamp", VAL: t }, z) },
    { name: "moveOnceBy(#UpWithClamp)", fn: (t, z) => TreeZipper.moveOnceBy({ NAME: "UpWithClamp", VAL: t }, z) },
    { name: "moveOnceBy(#DownWithClamp)", fn: (t, z) => TreeZipper.moveOnceBy({ NAME: "DownWithClamp", VAL: t }, z) },
  ];

  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const op of ops) {
    for (const times of negTimesList) {
      total++;
      const res = op.fn(times, zB);
      if (!res || !treeZipperEqual(res, zB)) {
        failures++;
        if (!firstExample) {
          const gotFocus = res ? TreeZipper.getFocusValue(res) : "None";
          firstExample = `TreeZipper.${op.name}(${times}, zB) => focus=${gotFocus} (expected unchanged "b")`;
        }
      }
    }
  }

  record(
    "real",
    "real_tree_clamp_negative",
    failures === 0,
    failures === 0
      ? `${total}/${total} TreeZipper negative move{Left,Right,Up,Down}TimesWithClamp & moveOnceBy cases returned zipper unchanged`
      : `${failures}/${total} failed — e.g. ${firstExample}`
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
