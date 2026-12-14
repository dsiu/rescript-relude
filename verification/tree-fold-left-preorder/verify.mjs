#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Tree.foldLeft pre-order traversal
 * (and Foldable / Fold_Map / toArray / toList / toNonEmptyList / Traversable consistency).
 *
 * Sync commit: 4bde60d (fix(tree): use pre-order traversal in Relude_Tree.foldLeft)
 * Covers:
 *   - src/Relude_Tree.res:241-252 (compiled to src/Relude_Tree.res.mjs:232-240)
 *   - src/Relude_Tree.res:254-274 (Foldable, Fold_Map, Fold_Map_Any, Fold_Map_Plus)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";
import * as Tree from "../../src/Relude_Tree.res.mjs";
import * as List from "../../src/Relude_List.res.mjs";
import * as Option from "../../src/Relude_Option.res.mjs";
import * as ReludeString from "../../src/Relude_String.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");

const treeResPath = path.join(repoRoot, "src/Relude_Tree.res");
const treeMjsPath = path.join(repoRoot, "src/Relude_Tree.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function arrayToList(arr) {
  let list = 0;
  for (let i = arr.length - 1; i >= 0; i--) {
    list = { hd: arr[i], tl: list };
  }
  return list;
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

function neaToArray(nea) {
  return [nea._0, ...nea._1];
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
const WriterApplicative = {
  pure: (a) => ({ log: [], val: a }),
  map: (f, fa) => ({ log: fa.log, val: f(fa.val) }),
  apply: (ff, fa) => ({ log: [...ff.log, ...fa.log], val: ff.val(fa.val) }),
};

const mkTree = (v, children = []) => Tree.make(v, arrayToList(children));

const testTrees = [
  { name: "singleton", tree: Tree.pure(42), preorder: [42] },
  { name: "single_child", tree: mkTree(1, [Tree.pure(2)]), preorder: [1, 2] },
  {
    name: "chain_depth_4",
    tree: mkTree(1, [mkTree(2, [mkTree(3, [Tree.pure(4)])])]),
    preorder: [1, 2, 3, 4],
  },
  {
    name: "testTree1",
    tree: mkTree(1, [Tree.pure(2), Tree.pure(3)]),
    preorder: [1, 2, 3],
  },
  {
    name: "testTree2",
    tree: mkTree(1, [
      mkTree(2, [Tree.pure(21), Tree.pure(22)]),
      mkTree(3, [Tree.pure(31), Tree.pure(32)]),
      mkTree(4, [Tree.pure(41), Tree.pure(42)]),
    ]),
    preorder: [1, 2, 21, 22, 3, 31, 32, 4, 41, 42],
  },
  {
    name: "unbalanced_deep",
    tree: mkTree(10, [
      mkTree(20, [mkTree(30, [Tree.pure(40)]), Tree.pure(31)]),
      Tree.pure(21),
      mkTree(22, [Tree.pure(32)]),
    ]),
    preorder: [10, 20, 30, 40, 31, 21, 22, 32],
  },
];

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const treeRes = fs.readFileSync(treeResPath, "utf8");
  const treeMjs = fs.readFileSync(treeMjsPath, "utf8");

  const syncIssues = [];

  if (typeof Tree.foldLeft !== "function" || typeof Tree.foldRight !== "function") {
    syncIssues.push("Tree.foldLeft or Tree.foldRight export missing");
  }

  // Post-fix checks: foldLeft applies f(init, value) first, then folds children left-to-right
  const resMatch = treeRes.match(/let rec foldLeft:[\s\S]*?let rec foldRight:/);
  if (
    !resMatch ||
    !resMatch[0].includes("let acc = f(init, value)") ||
    !resMatch[0].includes(
      "children->Relude_List.foldLeft((acc, child) => foldLeft(f, acc, child), acc, _)"
    )
  ) {
    syncIssues.push(
      "Relude_Tree.foldLeft (.res) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  const mjsMatch = treeMjs.match(/function foldLeft\([\s\S]*?function foldRight\(/);
  if (
    !mjsMatch ||
    !mjsMatch[0].includes("let acc = f(init, param.value);") ||
    !mjsMatch[0].includes(
      "return Relude_List.foldLeft((acc, child) => foldLeft(f, acc, child), acc, param.children);"
    )
  ) {
    syncIssues.push(
      "Relude_Tree.foldLeft (.res.mjs) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Tree.{res,res.mjs} matches modeled fixed implementation"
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
    fold_left_matches_to_list:
      'sat — counterexample: Node("a", ["b"]) yields toArray="ba" != toList="ab"',
    fold_left_matches_to_non_empty_list:
      "sat — counterexample: 2-level rose tree yields post-order != toNonEmptyList pre-order",
    fold_left_fold_right_duality:
      'sat — counterexample: rev(foldLeft(Node("a",["b"]))) = "ab" != foldRight visit order "ba"',
    fold_map_matches_traverse:
      'sat — counterexample: Fold_Map visits post-order "ba" != Traversable.traverse pre-order "ab"',
    fold_left_root_first_monoid_plus:
      'sat — counterexample: first element visited by foldLeft on Node("a",["b"]) is "b", not root "a"',
    fold_left_singleton_agrees:
      "sat — counterexample found for singleton leaf tree",
  };

  const passDetails = {
    fold_left_matches_to_list:
      "unsat (PROVED: toArray/foldLeft visitation order equals toList pre-order)",
    fold_left_matches_to_non_empty_list:
      "unsat (PROVED: 2-level nested foldLeft matches toNonEmptyList pre-order)",
    fold_left_fold_right_duality:
      "unsat (PROVED: rev(foldLeft order) equals foldRight right-to-left visit order)",
    fold_map_matches_traverse:
      "unsat (PROVED: Foldable.Fold_Map order equals Traversable.traverse pre-order)",
    fold_left_root_first_monoid_plus:
      "unsat (PROVED: foldLeft visits root value first before any children)",
    fold_left_singleton_agrees:
      "unsat (PROVED: for singleton leaf trees, foldLeft agrees with toList)",
  };

  const checkNames = [
    "fold_left_matches_to_list",
    "fold_left_matches_to_non_empty_list",
    "fold_left_fold_right_duality",
    "fold_map_matches_traverse",
    "fold_left_root_first_monoid_plus",
    "fold_left_singleton_agrees",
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
// 3. Real-code checks against compiled src/Relude_Tree.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Checks (compiled .res.mjs) ===");

// 3.1 real_to_list_equals_to_array_and_nel
{
  let failures = 0;
  let firstExample = null;

  for (const { name, tree, preorder } of testTrees) {
    const fromToList = listToArray(Tree.toList(tree));
    const fromToArray = Tree.toArray(tree);
    const fromNel = nelToArray(Tree.toNonEmptyList(tree));
    const fromNea = neaToArray(Tree.toNonEmptyArray(tree));

    const ok =
      isDeepStrictEqual(fromToList, preorder) &&
      isDeepStrictEqual(fromToArray, preorder) &&
      isDeepStrictEqual(fromNel, preorder) &&
      isDeepStrictEqual(fromNea, preorder);

    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `${name}: toArray=${JSON.stringify(fromToArray)} vs toList=${JSON.stringify(fromToList)}`;
      }
    }
  }

  record(
    "real",
    "real_to_list_equals_to_array_and_nel",
    failures === 0,
    failures === 0
      ? `${testTrees.length}/${testTrees.length} trees agreed across toList, toArray, toNonEmptyList, and toNonEmptyArray`
      : `${failures}/${testTrees.length} failed — e.g. ${firstExample}`
  );
}

// 3.2 real_fold_left_fold_right_duality
{
  let failures = 0;
  let firstExample = null;

  for (const { name, tree, preorder } of testTrees) {
    const foldLeftForward = Tree.foldLeft((acc, x) => [...acc, x], [], tree);
    const foldLeftReverse = Tree.foldLeft((acc, x) => [x, ...acc], [], tree);
    const foldRightForward = listToArray(
      Tree.foldRight((x, acc) => ({ hd: x, tl: acc }), 0, tree)
    );
    const foldRightReverse = Tree.foldRight((x, acc) => [...acc, x], [], tree);

    // Non-associative foldLeft must match Array.reduce on toList(tree)
    const foldLeftAssoc = Tree.foldLeft((acc, x) => `(${acc},${x})`, "0", tree);
    const expectedAssoc = preorder.reduce((acc, x) => `(${acc},${x})`, "0");

    const ok =
      isDeepStrictEqual(foldLeftForward, foldRightForward) &&
      isDeepStrictEqual(foldLeftReverse, foldRightReverse) &&
      foldLeftAssoc === expectedAssoc;

    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `${name}: foldLeft=${JSON.stringify(foldLeftForward)} vs foldRight=${JSON.stringify(foldRightForward)}`;
      }
    }
  }

  record(
    "real",
    "real_fold_left_fold_right_duality",
    failures === 0,
    failures === 0
      ? `${testTrees.length}/${testTrees.length} trees satisfied foldLeft/foldRight duality and non-associative left-fold order`
      : `${failures}/${testTrees.length} failed — e.g. ${firstExample}`
  );
}

// 3.3 real_fold_map_matches_traverse
{
  const FoldMapStr = Tree.Foldable.Fold_Map(ReludeString.Monoid);
  const FoldMapAnyList = Tree.Foldable.Fold_Map_Any(List.MonoidAny);
  const OptionPlus = { alt: Option.alt, empty: undefined };
  const FoldMapPlusOpt = Tree.Foldable.Fold_Map_Plus(OptionPlus);
  const TWriter = Tree.WithApplicative(WriterApplicative).Traversable;

  let failures = 0;
  let firstExample = null;

  for (const { name, tree, preorder } of testTrees) {
    const foldMapStr = FoldMapStr.fold_map((x) => `${x}-`, tree);
    const traversed = TWriter.traverse((x) => ({ log: [String(x)], val: x }), tree);
    const traverseStr = traversed.log.map((x) => `${x}-`).join("");

    const foldMapAny = listToArray(
      FoldMapAnyList.fold_map((x) => arrayToList([x * 10, x * 20]), tree)
    );
    const expectedAny = preorder.flatMap((x) => [x * 10, x * 20]);

    const foldMapPlusRoot = FoldMapPlusOpt.fold_map((x) => x, tree);
    const findRoot = Tree.find(() => true, tree);

    const ok =
      foldMapStr === traverseStr &&
      isDeepStrictEqual(foldMapAny, expectedAny) &&
      foldMapPlusRoot === Tree.getValue(tree) &&
      findRoot === Tree.getValue(tree);

    if (!ok) {
      failures++;
      if (!firstExample) {
        firstExample = `${name}: foldMap="${foldMapStr}" vs traverse="${traverseStr}", Fold_Map_Plus=${foldMapPlusRoot} vs root=${Tree.getValue(tree)}`;
      }
    }
  }

  record(
    "real",
    "real_fold_map_matches_traverse",
    failures === 0,
    failures === 0
      ? `${testTrees.length}/${testTrees.length} trees matched Fold_Map/Fold_Map_Any/Fold_Map_Plus/find with Traversable.traverse pre-order`
      : `${failures}/${testTrees.length} failed — e.g. ${firstExample}`
  );
}

// 3.4 real_singleton_and_commutative_folds
{
  let failures = 0;
  let firstExample = null;

  const single = Tree.pure(42);
  if (
    !isDeepStrictEqual(Tree.toArray(single), [42]) ||
    !isDeepStrictEqual(listToArray(Tree.toList(single)), [42])
  ) {
    failures++;
    firstExample = "singleton toArray/toList mismatch";
  }

  for (const { name, tree } of testTrees) {
    const sumL = Tree.foldLeft((acc, x) => acc + x, 0, tree);
    const sumR = Tree.foldRight((x, acc) => x + acc, 0, tree);
    if (sumL !== sumR) {
      failures++;
      if (!firstExample) {
        firstExample = `${name}: sumL=${sumL} != sumR=${sumR}`;
      }
    }
  }

  record(
    "real",
    "real_singleton_and_commutative_folds",
    failures === 0,
    failures === 0
      ? `${testTrees.length}/${testTrees.length} trees agreed on singleton conversions and commutative foldLeft/foldRight sums`
      : `${failures} failed — e.g. ${firstExample}`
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
