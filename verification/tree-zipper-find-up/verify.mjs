#!/usr/bin/env node
/**
 * Formal verification suite for Relude_TreeZipper.findUp, findDown, and find
 * single-visit / no-reentry traversal invariants.
 *
 * Sync commit: d62a824 (fix(tree-zipper): avoid redundant subtree traversal in findUp)
 * Covers:
 *   - src/Relude_TreeZipper.res:682-710 (findUp, findDown, find)
 *   - compiled src/Relude_TreeZipper.res.mjs:462-492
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
import * as TreeZipper from "../../src/Relude_TreeZipper.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");

const zipperResPath = path.join(repoRoot, "src/Relude_TreeZipper.res");
const zipperMjsPath = path.join(repoRoot, "src/Relude_TreeZipper.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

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

const leaf = (v) => Tree.pure(v);
const node = (v, kids) => Tree.make(v, arrayToList(kids));

// Test trees with unique integer node labels
const testTree1 = node(1, [
  node(2, [node(21, [leaf(211), leaf(212)]), leaf(22), leaf(23)]),
  node(3, [node(31, [leaf(311)])]),
  leaf(4),
]);

const testTree2 = node(1, [
  node(2, [
    node(21, [leaf(211), leaf(212), leaf(213)]),
    leaf(22),
    leaf(23),
    node(24, [
      leaf(241),
      leaf(242),
      node(243, [leaf(2431), leaf(2432), leaf(2433)]),
    ]),
  ]),
  leaf(3),
  leaf(4),
  node(5, [
    leaf(51),
    leaf(52),
    node(53, [leaf(531), leaf(532), leaf(533)]),
  ]),
]);

const deepTree = node(1, [
  node(10, [
    node(100, [
      node(1000, [leaf(10000), leaf(10001)]),
      leaf(1001),
    ]),
    node(101, [leaf(1010)]),
  ]),
  node(20, [
    node(200, [leaf(2000), leaf(2001)]),
    node(201, [leaf(2010)]),
  ]),
  node(30, [leaf(300)]),
]);

const testTrees = [
  { name: "singleton", tree: leaf(1) },
  { name: "testTree1", tree: testTree1 },
  { name: "testTree2", tree: testTree2 },
  { name: "deepTree", tree: deepTree },
];

// Enumerate all focus positions in a tree as zippers (DFS pre-order)
function allZipperPositions(tree) {
  const out = [];
  function walk(z) {
    out.push(z);
    let child = TreeZipper.moveDown(z);
    while (child !== undefined) {
      walk(child);
      child = TreeZipper.moveRight(child);
    }
  }
  walk(TreeZipper.fromTree(tree));
  return out;
}

function allNodeValues(tree) {
  return Tree.toArray(tree);
}

function strictDescendants(z) {
  const out = [];
  function walk(cur) {
    out.push(TreeZipper.getFocusValue(cur));
    let child = TreeZipper.moveDown(cur);
    while (child !== undefined) {
      walk(child);
      child = TreeZipper.moveRight(child);
    }
  }
  let child = TreeZipper.moveDown(z);
  while (child !== undefined) {
    walk(child);
    child = TreeZipper.moveRight(child);
  }
  return out;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(zipperResPath, "utf8");
  const mjsSrc = fs.readFileSync(zipperMjsPath, "utf8");
  const syncIssues = [];

  for (const fn of ["findInFocus", "findLeftOrRight", "findUp", "findDown", "find"]) {
    if (typeof TreeZipper[fn] !== "function") {
      syncIssues.push(`TreeZipper.${fn} export missing`);
    }
  }

  // Post-fix checks
  const resFindUp = resSrc.match(/and findUp:[\s\S]*?and findDown:/);
  if (
    !resFindUp ||
    !resFindUp[0].includes("findInFocus(pred, _)") ||
    !resFindUp[0].includes("findLeftOrRight(~checkFocus=false, pred, _)")
  ) {
    syncIssues.push(
      "Relude_TreeZipper.findUp (.res) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  const mjsFindUp = mjsSrc.match(/function findUp\([\s\S]*?function findRight\(/);
  if (
    !mjsFindUp ||
    !mjsFindUp[0].includes("findInFocus(pred, parentZipper)") ||
    !mjsFindUp[0].includes("findLeftOrRight(false, pred, parentZipper)")
  ) {
    syncIssues.push(
      "Relude_TreeZipper.findUp (.res.mjs) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  const mjsFindDown = mjsSrc.match(/function findDown\([\s\S]*?function find\(/);
  const mjsFindDownBody = mjsFindDown ? mjsFindDown[0].slice("function findDown(".length) : "";
  if (
    !mjsFindDown ||
    !mjsFindDownBody.includes("findRight(undefined, pred, extra)") ||
    mjsFindDownBody.includes("findDown(")
  ) {
    syncIssues.push(
      "Relude_TreeZipper.findDown (.res.mjs) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  const mjsFind = mjsSrc.match(/function find\([\s\S]*?function insertTreeWithPushLeft\(/);
  if (
    !mjsFind ||
    !mjsFind[0].includes("findLeftOrRight(undefined, pred, zipper)") ||
    !mjsFind[0].includes("findUp(pred, zipper)") ||
    mjsFind[0].includes("findDown(pred, zipper)")
  ) {
    syncIssues.push(
      "Relude_TreeZipper.find (.res.mjs) does not match modeled fixed implementation (update model.smt2!)"
    );
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_TreeZipper.{res,res.mjs} matches modeled fixed implementation"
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
    find_up_no_reentry_focus_level:
      "sat — counterexample: findUp re-visits focus and focus-level siblings 3x across 3 ancestor levels",
    find_up_single_visit_ancestors:
      "sat — counterexample: findUp re-visits parent 3x and grandparent 2x via findLeftOrRight(~checkFocus=true)",
    find_up_complements_find_left_or_right:
      "sat — counterexample: visits(findLeftOrRight) + visits(findUp) strictly exceeds total tree size",
    find_down_single_visit_descendants:
      "sat — counterexample: findDown re-visits leftmost child's descendants after findRight already searched them",
    find_exact_tree_size_on_miss:
      "sat — counterexample: find(z) on a miss performs redundant visits (> N)",
    find_up_root_zero_visits:
      "sat — counterexample: findUp at root performed non-zero visits",
  };

  const passDetails = {
    find_up_no_reentry_focus_level:
      "unsat (PROVED: findUp never re-enters focus subtree or focus-level siblings)",
    find_up_single_visit_ancestors:
      "unsat (PROVED: findUp visits each ancestor and ancestor-level sibling subtree at most once)",
    find_up_complements_find_left_or_right:
      "unsat (PROVED: findLeftOrRight and findUp form a disjoint partition of the entire tree)",
    find_down_single_visit_descendants:
      "unsat (PROVED: findDown visits every strict descendant exactly once)",
    find_exact_tree_size_on_miss:
      "unsat (PROVED: find on a miss visits every node in the tree exactly once)",
    find_up_root_zero_visits:
      "unsat (PROVED: findUp at root performs 0 visits)",
  };

  const checkNames = [
    "find_up_no_reentry_focus_level",
    "find_up_single_visit_ancestors",
    "find_up_complements_find_left_or_right",
    "find_down_single_visit_descendants",
    "find_exact_tree_size_on_miss",
    "find_up_root_zero_visits",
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
// 3. Real-code checks against compiled src/Relude_TreeZipper.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Checks (compiled .res.mjs) ===");

// 3.1 real_find_up_single_visit_and_no_reentry
{
  let totalChecked = 0;
  let failures = 0;
  let firstExample = null;

  for (const { name, tree } of testTrees) {
    const allNodes = new Set(allNodeValues(tree));
    const positions = allZipperPositions(tree);

    for (const z of positions) {
      totalChecked++;
      const lrVisits = [];
      TreeZipper.findLeftOrRight(undefined, (x) => {
        lrVisits.push(x);
        return false;
      }, z);
      const lrSet = new Set(lrVisits);

      const upVisits = [];
      const res = TreeZipper.findUp((x) => {
        upVisits.push(x);
        return false;
      }, z);
      const upSet = new Set(upVisits);

      const expectedUpSize = allNodes.size - lrSet.size;
      const noDuplicates = upVisits.length === upSet.size;
      const noOverlap = [...upSet].every((v) => !lrSet.has(v));
      const exactComplement = upSet.size === expectedUpSize && res === undefined;

      if (!noDuplicates || !noOverlap || !exactComplement) {
        failures++;
        if (!firstExample) {
          firstExample = `${name}@${TreeZipper.getFocusValue(z)}: upVisits=${upVisits.length} (unique=${upSet.size}, expected=${expectedUpSize}, overlap=${[...upSet].filter((v) => lrSet.has(v)).length})`;
        }
      }
    }
  }

  record(
    "real",
    "real_find_up_single_visit_and_no_reentry",
    failures === 0,
    failures === 0
      ? `${totalChecked}/${totalChecked} positions had 0 duplicate visits and exact complement of findLeftOrRight`
      : `${failures}/${totalChecked} failed — e.g. ${firstExample}`
  );
}

// 3.2 real_find_up_hits_and_search_order
{
  let failures = 0;
  let firstExample = null;
  let checks = 0;

  // Focus on 212 in testTree1:
  //   parent = 21 (right siblings 22, 23)
  //   grandparent = 2 (right siblings 3 -> 31 -> 311, 4)
  //   root = 1
  const z212 = TreeZipper.moveRight(
    TreeZipper.moveDownTimes(3, TreeZipper.fromTree(testTree1))
  );

  // Expected exact visit order on miss from 212:
  //   level 21: 21, 22, 23
  //   level 2:  2, 3, 31, 311, 4
  //   level 1:  1
  const expectedOrder = [21, 22, 23, 2, 3, 31, 311, 4, 1];
  const actualOrder = [];
  TreeZipper.findUp((x) => {
    actualOrder.push(x);
    return false;
  }, z212);
  checks++;
  if (!isDeepStrictEqual(actualOrder, expectedOrder)) {
    failures++;
    firstExample = `visit order from 212: got ${JSON.stringify(actualOrder)}, expected ${JSON.stringify(expectedOrder)}`;
  }

  // Every node in expectedOrder must be found with zero duplicate visits
  for (const target of expectedOrder) {
    checks++;
    const seen = [];
    const found = TreeZipper.findUp((x) => {
      seen.push(x);
      return x === target;
    }, z212);
    const hasDup = seen.length !== new Set(seen).size;
    if (found === undefined || TreeZipper.getFocusValue(found) !== target || hasDup) {
      failures++;
      if (!firstExample) {
        firstExample = `target=${target}: found=${found && TreeZipper.getFocusValue(found)}, seen=${JSON.stringify(seen)}`;
      }
    }
  }

  // Nodes at z212's own level (212 itself and sibling 211) must NOT be returned by findUp
  for (const sameLevelTarget of [211, 212]) {
    checks++;
    const found = TreeZipper.findUp((x) => x === sameLevelTarget, z212);
    if (found !== undefined) {
      failures++;
      if (!firstExample) {
        firstExample = `same-level target ${sameLevelTarget} unexpectedly found by findUp`;
      }
    }
  }

  record(
    "real",
    "real_find_up_hits_and_search_order",
    failures === 0,
    failures === 0
      ? `${checks}/${checks} hit/miss and search-order checks passed`
      : `${failures}/${checks} failed — e.g. ${firstExample}`
  );
}

// 3.3 real_find_down_single_visit_and_hits
{
  let totalChecked = 0;
  let failures = 0;
  let firstExample = null;

  for (const { name, tree } of testTrees) {
    const positions = allZipperPositions(tree);
    for (const z of positions) {
      totalChecked++;
      const expected = strictDescendants(z);
      const visits = [];
      const res = TreeZipper.findDown((x) => {
        visits.push(x);
        return false;
      }, z);

      if (res !== undefined || !isDeepStrictEqual(visits, expected)) {
        failures++;
        if (!firstExample) {
          firstExample = `${name}@${TreeZipper.getFocusValue(z)}: visits=${visits.length} vs expected=${expected.length}`;
        }
      }
    }
  }

  record(
    "real",
    "real_find_down_single_visit_and_hits",
    failures === 0,
    failures === 0
      ? `${totalChecked}/${totalChecked} positions visited every strict descendant exactly once in DFS order`
      : `${failures}/${totalChecked} failed — e.g. ${firstExample}`
  );
}

// 3.4 real_find_exact_partition_all_positions
{
  let totalChecked = 0;
  let failures = 0;
  let firstExample = null;

  for (const { name, tree } of testTrees) {
    const allNodes = allNodeValues(tree);
    const positions = allZipperPositions(tree);

    for (const z of positions) {
      totalChecked++;
      const visits = [];
      const miss = TreeZipper.find((x) => {
        visits.push(x);
        return false;
      }, z);

      const uniqueVisits = new Set(visits);
      const exactMiss =
        miss === undefined &&
        visits.length === allNodes.length &&
        uniqueVisits.size === allNodes.length;

      let allFound = true;
      if (exactMiss) {
        for (const target of allNodes) {
          const found = TreeZipper.find((x) => x === target, z);
          if (
            found === undefined ||
            TreeZipper.getFocusValue(found) !== target ||
            !isDeepStrictEqual(
              TreeZipper.getFocusTree(TreeZipper.moveUpToTop(found)),
              tree
            )
          ) {
            allFound = false;
            if (!firstExample) {
              firstExample = `${name}@${TreeZipper.getFocusValue(z)} failed to find ${target}`;
            }
            break;
          }
        }
      }

      if (!exactMiss || !allFound) {
        failures++;
        if (!firstExample) {
          firstExample = `${name}@${TreeZipper.getFocusValue(z)}: find miss visited ${visits.length} nodes (unique=${uniqueVisits.size}, treeSize=${allNodes.length})`;
        }
      }
    }
  }

  record(
    "real",
    "real_find_exact_partition_all_positions",
    failures === 0,
    failures === 0
      ? `${totalChecked}/${totalChecked} positions visited every node exactly once on miss and found every target`
      : `${failures}/${totalChecked} failed — e.g. ${firstExample}`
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
