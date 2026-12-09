#!/usr/bin/env node
/**
 * Formal verification suite for Relude_SequenceZipper.moveToIndexWithMod and Relude_List_Base.chunk.
 *
 * Sync commit: b367e07 (fix(zipper,list): use Euclidean modulo in moveToIndexWithMod and guard size < 1 in List.chunk)
 * Covers:
 *   - src/Relude_SequenceZipper.res:644-652 (compiled to src/Relude_SequenceZipper.res.mjs:357-362)
 *   - src/list/Relude_List_Base.res:558-562 (compiled to src/list/Relude_List_Base.res.mjs:505-517)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as ListZipper from "../../src/Relude_ListZipper.res.mjs";
import * as ArrayZipper from "../../src/Relude_ArrayZipper.res.mjs";
import * as ListBase from "../../src/list/Relude_List_Base.res.mjs";
import * as ArrayBase from "../../src/array/Relude_Array_Base.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");

const zipperResPath = path.join(repoRoot, "src/Relude_SequenceZipper.res");
const zipperMjsPath = path.join(repoRoot, "src/Relude_SequenceZipper.res.mjs");
const listBaseResPath = path.join(repoRoot, "src/list/Relude_List_Base.res");
const listBaseMjsPath = path.join(repoRoot, "src/list/Relude_List_Base.res.mjs");
const zipperSmtPath = path.join(__dirname, "zipper_mod.smt2");
const listChunkSmtPath = path.join(__dirname, "list_chunk.smt2");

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

function nestedArraysEqual(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (!arraysEqual(a[i], b[i])) return false;
  }
  return true;
}

function euclidMod(target, len) {
  const r = target % len;
  return r < 0 ? r + len : r;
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

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const zipperRes = fs.readFileSync(zipperResPath, "utf8");
  const zipperMjs = fs.readFileSync(zipperMjsPath, "utf8");
  const listBaseRes = fs.readFileSync(listBaseResPath, "utf8");
  const listBaseMjs = fs.readFileSync(listBaseMjsPath, "utf8");

  const syncIssues = [];

  if (typeof ListZipper.moveToIndexWithMod !== "function") {
    syncIssues.push("Relude_ListZipper.moveToIndexWithMod export is missing or not a function");
  }
  if (typeof ArrayZipper.moveToIndexWithMod !== "function") {
    syncIssues.push("Relude_ArrayZipper.moveToIndexWithMod export is missing or not a function");
  }
  if (typeof ListBase.chunk !== "function") {
    syncIssues.push("Relude_List_Base.chunk export is missing or not a function");
  }
  if (typeof ArrayBase.chunk !== "function") {
    syncIssues.push("Relude_Array_Base.chunk export is missing or not a function");
  }

  // Check src/Relude_SequenceZipper.res against fixed Euclidean-modulo model
  const zipperResMatch = zipperRes.match(/let moveToIndexWithMod:[\s\S]*?\n  \}/);
  if (!zipperResMatch) {
    syncIssues.push("moveToIndexWithMod not found in src/Relude_SequenceZipper.res");
  } else {
    const body = zipperResMatch[0];
    if (!body.includes("let len = length(z)")) {
      syncIssues.push("moveToIndexWithMod (.res) missing `let len = length(z)` (update zipper_mod.smt2!)");
    }
    if (!body.includes("let rem = mod(target, len)")) {
      syncIssues.push("moveToIndexWithMod (.res) missing `let rem = mod(target, len)` (update zipper_mod.smt2!)");
    }
    if (!body.includes("switch rem < 0")) {
      syncIssues.push("moveToIndexWithMod (.res) missing `switch rem < 0` (update zipper_mod.smt2!)");
    }
    if (!body.includes("rem + len")) {
      syncIssues.push("moveToIndexWithMod (.res) missing `rem + len` (update zipper_mod.smt2!)");
    }
    if (!body.includes("moveToIndex(modTarget, z)->Relude_Option.getOrThrow")) {
      syncIssues.push("moveToIndexWithMod (.res) missing `moveToIndex(modTarget, z)->Relude_Option.getOrThrow`");
    }
  }

  // Check src/Relude_SequenceZipper.res.mjs against fixed Euclidean-modulo model
  const zipperMjsMatch = zipperMjs.match(/let moveToIndexWithMod = [\s\S]*?\n  \};/);
  if (!zipperMjsMatch) {
    syncIssues.push("moveToIndexWithMod not found in src/Relude_SequenceZipper.res.mjs");
  } else {
    const body = zipperMjsMatch[0];
    if (!body.includes("Primitive_int.mod_(target, len)")) {
      syncIssues.push("moveToIndexWithMod (.res.mjs) missing `Primitive_int.mod_(target, len)`");
    }
    if (!body.includes("rem < 0 ? rem + len | 0 : rem")) {
      syncIssues.push("moveToIndexWithMod (.res.mjs) missing `rem < 0 ? rem + len | 0 : rem` (update zipper_mod.smt2!)");
    }
    if (!body.includes("return Relude_Option.getOrThrow(moveToIndex(modTarget, z));")) {
      syncIssues.push("moveToIndexWithMod (.res.mjs) missing `Relude_Option.getOrThrow(moveToIndex(modTarget, z))`");
    }
  }

  // Check src/list/Relude_List_Base.res against fixed `size < 1` guarded model
  const chunkResMatch = listBaseRes.match(/let rec chunk:[\s\S]*?\n  \}/);
  if (!chunkResMatch) {
    syncIssues.push("chunk not found in src/list/Relude_List_Base.res");
  } else {
    const body = chunkResMatch[0];
    if (!body.includes("switch size < 1 || xs->Relude_List_Instances.length <= size")) {
      syncIssues.push("chunk (.res) missing `switch size < 1 || xs->Relude_List_Instances.length <= size` (update list_chunk.smt2!)");
    }
  }

  // Check src/list/Relude_List_Base.res.mjs against fixed `size < 1` guarded model
  const chunkMjsMatch = listBaseMjs.match(/function chunk\([\s\S]*?\n\}/);
  if (!chunkMjsMatch) {
    syncIssues.push("chunk not found in src/list/Relude_List_Base.res.mjs");
  } else {
    const body = chunkMjsMatch[0];
    if (!body.includes("if (size < 1 || Relude_List_Instances.length(xs) <= size)")) {
      syncIssues.push("chunk (.res.mjs) missing `if (size < 1 || Relude_List_Instances.length(xs) <= size)` (update list_chunk.smt2!)");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_SequenceZipper.{res,res.mjs} and src/list/Relude_List_Base.{res,res.mjs} match modeled implementations"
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

  const zipperParsed = runZ3File(zipperSmtPath);
  const listChunkParsed = runZ3File(listChunkSmtPath);

  const counterexamples = {
    zipper_mod_in_bounds:
      "sat — counterexample: target < 0 not divisible by len (e.g. target=-1, len=2) yields truncated rem(target, len) < 0, outside [0, len) so moveToIndex returns None and getOrThrow throws",
    zipper_mod_exact_euclidean_no_overflow:
      "sat — counterexample: negative target not divisible by len yields negative truncated remainder instead of Euclidean modulo in [0, len)",
    zipper_mod_non_negative_compat:
      "sat — counterexample found for non-negative target (unexpected regression)",
    chunk_termination_measure:
      "sat — counterexample: size <= 0 and n >= 1 (e.g. size=0, n=1) skips base_case (n <= size is false) and recurses with drop_len(size, n) == n (not strictly decreasing -> infinite recursion)",
    chunk_non_positive_single_chunk:
      "sat — counterexample: size <= 0 and n >= 1 fails base_case (n <= size is false) instead of returning list{xs} like Relude_Array_Base.chunk",
    chunk_positive_step_invariants:
      "sat — counterexample found for positive size step invariants (unexpected regression)",
  };

  const passDetails = {
    zipper_mod_in_bounds:
      "unsat (PROVED for all 32-bit signed target and len > 0: 0 <= modTarget < len)",
    zipper_mod_exact_euclidean_no_overflow:
      "unsat (PROVED for all 32-bit signed target and len >= 1: modTarget is the unique Euclidean modulo without 32-bit overflow)",
    zipper_mod_non_negative_compat:
      "unsat (PROVED for all 32-bit signed target >= 0 and len >= 1: modTarget == rem(target, len))",
    chunk_termination_measure:
      "unsat (PROVED for all n >= 0 and all size: non-base recursive call strictly decreases list length 0 <= drop_len < n)",
    chunk_non_positive_single_chunk:
      "unsat (PROVED for all n >= 0 and size <= 0: base_case holds immediately, returning list{xs})",
    chunk_positive_step_invariants:
      "unsat (PROVED for all n >= 0, size >= 1, n > size: take_len == size, drop_len == n - size >= 1, take_len + drop_len == n)",
  };

  const z3Checks = [
    ["zipper_mod_in_bounds", zipperParsed],
    ["zipper_mod_exact_euclidean_no_overflow", zipperParsed],
    ["zipper_mod_non_negative_compat", zipperParsed],
    ["chunk_termination_measure", listChunkParsed],
    ["chunk_non_positive_single_chunk", listChunkParsed],
    ["chunk_positive_step_invariants", listChunkParsed],
  ];

  for (const [name, parsed] of z3Checks) {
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
// 3. Real-code checks against compiled .res.mjs modules
// ============================================================================
console.log("\n=== 3. Real-Code Checks (compiled .res.mjs) ===");

const zippers = [
  { label: "ListZipper", mod: ListZipper },
  { label: "ArrayZipper", mod: ArrayZipper },
];

// 3.1 real_zipper_mod_non_negative
{
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of zippers) {
    for (let len = 1; len <= 7; len++) {
      const items = Array.from({ length: len }, (_, i) => i);
      const z0 = mod.fromArray(items);
      for (let target = 0; target <= 20; target++) {
        total++;
        const expected = target % len;
        try {
          const moved = mod.moveToIndexWithMod(target, z0);
          const focus = mod.getFocus(moved);
          const asArray = mod.toArray(moved);
          const asList = listToArray(mod.toList(moved));
          if (focus !== expected || !arraysEqual(asArray, items) || !arraysEqual(asList, items)) {
            failures++;
            if (!firstExample) {
              firstExample = `${label} len=${len} target=${target}: focus=${focus} (expected ${expected}), toArray=[${asArray}]`;
            }
          }
        } catch (err) {
          failures++;
          if (!firstExample) {
            firstExample = `${label} len=${len} target=${target}: threw ${err?.name ?? "Error"}: ${err?.message ?? err}`;
          }
        }
      }
    }
  }

  record(
    "real",
    "real_zipper_mod_non_negative",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper non-negative targets (0..20, len 1..7) moved to exact focus and preserved sequence`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.2 real_zipper_mod_negative_and_extremes
{
  const targets = [-1, -2, -3, -5, -7, -100, -2147483648, 2147483647];
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const { label, mod } of zippers) {
    for (let len = 1; len <= 7; len++) {
      const items = Array.from({ length: len }, (_, i) => i);
      const z0 = mod.fromArray(items);
      for (const target of targets) {
        total++;
        const expected = euclidMod(target, len);
        try {
          const moved = mod.moveToIndexWithMod(target, z0);
          const focus = mod.getFocus(moved);
          const asArray = mod.toArray(moved);
          const asList = listToArray(mod.toList(moved));
          if (focus !== expected || !arraysEqual(asArray, items) || !arraysEqual(asList, items)) {
            failures++;
            if (!firstExample) {
              firstExample = `${label} len=${len} target=${target}: focus=${focus} (expected ${expected}), toArray=[${asArray}]`;
            }
          }
        } catch (err) {
          failures++;
          if (!firstExample) {
            firstExample = `${label} len=${len} target=${target}: threw ${err?.RE_EXN_ID ?? err?.name ?? "Error"} (${err?._1 ?? err?.message ?? err})`;
          }
        }
      }
    }
  }

  record(
    "real",
    "real_zipper_mod_negative_and_extremes",
    failures === 0,
    failures === 0
      ? `${total}/${total} ListZipper & ArrayZipper negative/extreme targets (len 1..7) moved to Euclidean focus without throwing`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.3 real_list_chunk_positive
{
  const sizes = [1, 2, 3, 4, 5, 10];
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const size of sizes) {
    for (let len = 0; len <= 16; len++) {
      total++;
      const arr = Array.from({ length: len }, (_, i) => i);
      const xs = arrayToList(arr);
      try {
        const listChunks = listToArray(ListBase.chunk(size, xs)).map(listToArray);
        const arrayChunks = ArrayBase.chunk(size, arr);
        const flattened = listChunks.flat();

        let chunkSizesOk = true;
        if (len === 0) {
          chunkSizesOk = listChunks.length === 1 && listChunks[0].length === 0;
        } else {
          for (let i = 0; i < listChunks.length; i++) {
            const cLen = listChunks[i].length;
            if (i < listChunks.length - 1) {
              if (cLen !== size) chunkSizesOk = false;
            } else {
              if (cLen < 1 || cLen > size) chunkSizesOk = false;
            }
          }
        }

        if (
          !arraysEqual(flattened, arr) ||
          !chunkSizesOk ||
          !nestedArraysEqual(listChunks, arrayChunks)
        ) {
          failures++;
          if (!firstExample) {
            firstExample = `size=${size} len=${len}: listChunks=${JSON.stringify(listChunks)}, arrayChunks=${JSON.stringify(arrayChunks)}`;
          }
        }
      } catch (err) {
        failures++;
        if (!firstExample) {
          firstExample = `size=${size} len=${len}: threw ${err?.name ?? "Error"}: ${err?.message ?? err}`;
        }
      }
    }
  }

  record(
    "real",
    "real_list_chunk_positive",
    failures === 0,
    failures === 0
      ? `${total}/${total} positive chunk sizes ({${sizes.join(", ")}}) across lengths 0..16 preserve flatten, chunk size bounds, and Array.chunk parity`
      : `${failures}/${total} failed — e.g. ${firstExample}`
  );
}

// 3.4 real_list_chunk_non_positive
{
  const sizes = [0, -1, -2, -100, -2147483648];
  let total = 0;
  let failures = 0;
  let firstExample = null;

  for (const size of sizes) {
    for (let len = 0; len <= 5; len++) {
      total++;
      const arr = Array.from({ length: len }, (_, i) => i);
      const xs = arrayToList(arr);
      const expected = ArrayBase.chunk(size, arr);
      try {
        const listChunks = listToArray(ListBase.chunk(size, xs)).map(listToArray);
        if (!nestedArraysEqual(listChunks, expected)) {
          failures++;
          if (!firstExample) {
            firstExample = `size=${size} len=${len}: got ${JSON.stringify(listChunks)}, expected ${JSON.stringify(expected)}`;
          }
        }
      } catch (err) {
        failures++;
        if (!firstExample) {
          firstExample = `size=${size} len=${len}: threw ${err?.name ?? "Error"}: ${err?.message ?? err}`;
        }
      }
    }
  }

  record(
    "real",
    "real_list_chunk_non_positive",
    failures === 0,
    failures === 0
      ? `${total}/${total} non-positive chunk sizes ({${sizes.join(", ")}}) across lengths 0..5 terminate and match Array.chunk (list{xs})`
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
