#!/usr/bin/env node
/**
 * Formal verification suite for Relude_SequenceZipper.WithSequence.Traversable.traverse
 * (inherited by Relude_ListZipper and Relude_ArrayZipper).
 *
 * Sync commit: 05ce354 (fix(zipper): traverse left sequence in logical order in SequenceZipper.Traversable)
 * Covers:
 *   - src/Relude_SequenceZipper.res:253-260 (compiled to src/Relude_SequenceZipper.res.mjs:138-143)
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
import * as Option from "../../src/Relude_Option.res.mjs";
import * as List from "../../src/Relude_List.res.mjs";
import * as Validation from "../../src/Relude_Validation.res.mjs";
import * as NonEmpty from "../../src/Relude_NonEmpty.res.mjs";
import * as ReludeString from "../../src/Relude_String.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");

const seqZipperResPath = path.join(repoRoot, "src/Relude_SequenceZipper.res");
const seqZipperMjsPath = path.join(repoRoot, "src/Relude_SequenceZipper.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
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

function nelToArray(nel) {
  return [nel._0, ...listToArray(nel._1)];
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

// Pure Writer-like recording Applicative:
//   t<'a> = { log: string[], val: 'a }
//   pure(a) = { log: [], val: a }
//   map(f, fa) = { log: fa.log, val: f(fa.val) }
//   apply(ff, fa) = { log: [...ff.log, ...fa.log], val: ff.val(fa.val) }
const WriterApplicative = {
  pure: (a) => ({ log: [], val: a }),
  map: (f, fa) => ({ log: fa.log, val: f(fa.val) }),
  apply: (ff, fa) => ({ log: [...ff.log, ...fa.log], val: ff.val(fa.val) }),
};

const ValidationNel = Validation.WithErrors(NonEmpty.List.SemigroupAny)({});

const seqZippers = [
  { label: "ListZipper", mod: ListZipper },
  { label: "ArrayZipper", mod: ArrayZipper },
];

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const seqRes = fs.readFileSync(seqZipperResPath, "utf8");
  const seqMjs = fs.readFileSync(seqZipperMjsPath, "utf8");

  const syncIssues = [];

  for (const { label, mod } of seqZippers) {
    if (typeof mod.Traversable !== "function") {
      syncIssues.push(`${label}.Traversable functor export missing`);
    }
  }

  // Post-fix checks: Traversable.traverse traverses S.reverse(left) and reconstructs make(S.reverse(x), y, z)
  const resMatch = seqRes.match(/let traverse:[\s\S]*?let sequence:/);
  if (
    !resMatch ||
    !resMatch[0].includes("STraversable.traverse(f, S.reverse(left))") ||
    !resMatch[0].includes("make(S.reverse(x), y, z)")
  ) {
    syncIssues.push(
      "SequenceZipper.Traversable.traverse (.res) does not match fixed model (update model.smt2!)"
    );
  }

  const mjsMatch = seqMjs.match(/let traverse = [\s\S]*?let sequence = /);
  if (
    !mjsMatch ||
    !mjsMatch[0].includes("STraversable.traverse(f, S.reverse(param._0))") ||
    !mjsMatch[0].includes("_0: S.reverse(x)")
  ) {
    syncIssues.push(
      "SequenceZipper.Traversable.traverse (.res.mjs) does not match fixed model (update model.smt2!)"
    );
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_SequenceZipper.{res,res.mjs} matches modeled fixed implementation"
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
    traverse_matches_fold_map:
      'sat — counterexample: left="ab" visits "ab..." instead of foldMap order "ba..."',
    traverse_preserves_zipper_storage:
      "sat — counterexample: traverse altered internal reversed left storage",
    traverse_move_left_invariance:
      'sat — counterexample: moving focus left changes traversal order (e.g., Zipper("ab","c","") visits "abc", after moveLeft Zipper("b","a","c") visits "bac")',
    traverse_move_right_invariance:
      'sat — counterexample: moving focus right changes traversal order (e.g., Zipper("a","b","c") visits "abc", after moveRight Zipper("ba","c","") visits "bac")',
    traverse_reverse_duality:
      'sat — counterexample: reversing Zipper("ab","c","") does not reverse traversal order',
    traverse_empty_or_singleton_left:
      "sat — counterexample found for len(left) <= 1",
  };

  const passDetails = {
    traverse_matches_fold_map:
      "unsat (PROVED: traverse effect order equals Foldable.foldMap order rev(left) ++ focus ++ right)",
    traverse_preserves_zipper_storage:
      "unsat (PROVED: traverse preserves internal reversed left storage via rev(rev(left)) == left)",
    traverse_move_left_invariance:
      "unsat (PROVED: traverse effect order is invariant under moveLeft)",
    traverse_move_right_invariance:
      "unsat (PROVED: traverse effect order is invariant under moveRight)",
    traverse_reverse_duality:
      "unsat (PROVED: traverse(reverse(z)) reverses traversal effect order)",
    traverse_empty_or_singleton_left:
      "unsat (PROVED: for len(left) <= 1, traverse order agrees with foldMap order)",
  };

  const checkNames = [
    "traverse_matches_fold_map",
    "traverse_preserves_zipper_storage",
    "traverse_move_left_invariance",
    "traverse_move_right_invariance",
    "traverse_reverse_duality",
    "traverse_empty_or_singleton_left",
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

// 3.1 real_traverse_matches_fold_map (Writer recording Applicative + Traversable Identity)
{
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    const TWriter = mod.Traversable(WriterApplicative);
    const FoldMapStr = mod.Foldable.Fold_Map(ReludeString.Monoid);

    for (let len = 1; len <= 6; len++) {
      const items = Array.from({ length: len }, (_, i) => i + 1);
      const zStart = mod.fromArray(items);
      for (let pos = 0; pos < len; pos++) {
        total++;
        const z = mod.moveToIndexWithClamp(pos, zStart);
        const expectedOrder = items.map(String);
        const foldMapOrder = FoldMapStr.fold_map((x) => String(x), z);
        const res = TWriter.traverse((x) => ({ log: [String(x)], val: x }), z);

        const orderMatchesFoldMap =
          isDeepStrictEqual(res.log, expectedOrder) &&
          res.log.join("") === foldMapOrder;
        const identityPreserved =
          isDeepStrictEqual(res.val, z) &&
          isDeepStrictEqual(mod.toArray(res.val), items);

        if (!orderMatchesFoldMap || !identityPreserved) {
          failures++;
          if (!firstExample) {
            firstExample = `${label}(len=${len}, pos=${pos}): log=${JSON.stringify(res.log)} vs foldMap="${foldMapOrder}", identity=${identityPreserved}`;
          }
        }
      }
    }
  }

  record(
    "real",
    "real_traverse_matches_fold_map",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper Writer traversals matched Foldable.foldMap order and preserved zipper identity`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.2 real_traverse_focus_invariance_validation (Validation with NonEmpty.List error accumulation)
{
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    const TVal = mod.Traversable(ValidationNel.Applicative);
    for (let len = 1; len <= 6; len++) {
      const items = Array.from({ length: len }, (_, i) => i + 1);
      const zStart = mod.fromArray(items);
      for (let pos = 0; pos < len; pos++) {
        total++;
        const z = mod.moveToIndexWithClamp(pos, zStart);
        const res = TVal.traverse((x) => Validation.errorNel(x), z);
        const gotErrors = res.TAG === "VError" ? nelToArray(res._0) : null;
        if (!isDeepStrictEqual(gotErrors, items)) {
          failures++;
          if (!firstExample) {
            firstExample = `${label}(len=${len}, pos=${pos}): VError=${JSON.stringify(gotErrors)} (expected ${JSON.stringify(items)})`;
          }
        }
      }
    }
  }

  record(
    "real",
    "real_traverse_focus_invariance_validation",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper Validation traversals accumulated errors in logical order across all focus positions`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.3 real_traverse_focus_invariance_list (List Applicative non-commutative Cartesian product + sequence)
{
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    const TList = mod.Traversable(List.Applicative);
    const items = [1, 2, 3, 4];
    const zStart = mod.fromArray(items);
    const f = (x) => ({ hd: x, tl: { hd: x * 10, tl: 0 } });

    const baseline = listToArray(TList.traverse(f, zStart)).map((z) => mod.toArray(z));

    for (let pos = 0; pos < items.length; pos++) {
      total++;
      const z = mod.moveToIndexWithClamp(pos, zStart);
      const traversed = listToArray(TList.traverse(f, z)).map((zz) => mod.toArray(zz));
      const sequenced = listToArray(TList.sequence(mod.map(f, z))).map((zz) => mod.toArray(zz));
      if (
        !isDeepStrictEqual(traversed, baseline) ||
        !isDeepStrictEqual(sequenced, baseline)
      ) {
        failures++;
        if (!firstExample) {
          const diffIdx = traversed.findIndex((row, idx) => !isDeepStrictEqual(row, baseline[idx]));
          firstExample = `${label}(pos=${pos}): Cartesian order[${diffIdx}]=${JSON.stringify(traversed[diffIdx])} != baseline[${diffIdx}]=${JSON.stringify(baseline[diffIdx])}`;
        }
      }
    }
  }

  record(
    "real",
    "real_traverse_focus_invariance_list",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper List.Applicative traverse & sequence Cartesian orders matched across all focus positions`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.4 real_traverse_option_structure (Option Applicative structure & short-circuit preservation)
{
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of seqZippers) {
    const TOpt = mod.Traversable(Option.Applicative);
    for (let len = 1; len <= 5; len++) {
      const items = Array.from({ length: len }, (_, i) => i + 1);
      const expectedMapped = items.map((x) => x * 10);
      const zStart = mod.fromArray(items);
      for (let pos = 0; pos < len; pos++) {
        total++;
        const z = mod.moveToIndexWithClamp(pos, zStart);
        const mappedZ = mod.map((x) => x * 10, z);
        const someRes = TOpt.traverse((x) => x * 10, z);
        const noneRes = TOpt.traverse((x) => (x === 1 ? undefined : x * 10), z);

        if (
          !isDeepStrictEqual(someRes, mappedZ) ||
          !isDeepStrictEqual(mod.toArray(someRes), expectedMapped) ||
          noneRes !== undefined
        ) {
          failures++;
          if (!firstExample) {
            firstExample = `${label}(len=${len}, pos=${pos}): Option traverse mismatch`;
          }
        }
      }
    }
  }

  record(
    "real",
    "real_traverse_option_structure",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper Option.Applicative traversals preserved zipper structure and None propagation`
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
