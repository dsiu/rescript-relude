#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO.debounce physical equality (`===`).
 *
 * Sync commit: c18372b (fix(io): run cooldown timer for Relude_IO.debounce(~immediate=true) leading calls)
 * Covers:
 *   - src/Relude_IO.res:1330-1366 (compiled to src/Relude_IO.res.mjs:1905-1964)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs module).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Primitive_object from "@rescript/runtime/lib/es6/Primitive_object.js";
import * as IO from "../../src/Relude_IO.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const ioResPath = path.join(repoRoot, "src/Relude_IO.res");
const ioMjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "debounce_equality.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

/**
 * Deterministic mocked-timeout harness replacing globalThis.setTimeout
 * for the duration of `fn`, always restoring the original in `finally`.
 */
function withMockedTimeouts(fn) {
  const origSetTimeout = globalThis.setTimeout;
  const origClearTimeout = globalThis.clearTimeout;
  let nextId = 1;
  const pending = new Map();

  globalThis.setTimeout = (cb, delayMs) => {
    const id = nextId++;
    pending.set(id, { cb, delayMs });
    return id;
  };
  globalThis.clearTimeout = (id) => {
    pending.delete(id);
  };

  const clock = {
    pendingCount: () => pending.size,
    flushAll: () => {
      let ran = 0;
      while (pending.size > 0) {
        const [id, entry] = pending.entries().next().value;
        pending.delete(id);
        entry.cb();
        ran++;
      }
      return ran;
    },
  };

  try {
    return fn(clock);
  } finally {
    globalThis.setTimeout = origSetTimeout;
    globalThis.clearTimeout = origClearTimeout;
  }
}

function extractDebounceRes(src) {
  const match = src.match(/let debounce:[\s\S]*?(?=\n@ocaml\.doc|\nlet throttle)/);
  return match ? match[0] : null;
}

function extractDebounceMjs(src) {
  const match = src.match(/function debounce\([\s\S]*?\n\}/);
  return match ? match[0] : null;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const ioRes = fs.readFileSync(ioResPath, "utf8");
  const ioMjs = fs.readFileSync(ioMjsPath, "utf8");
  const syncIssues = [];

  if (typeof IO.debounce !== "function") {
    syncIssues.push("Relude_IO.debounce export is missing or not a function");
  }

  const resBody = extractDebounceRes(ioRes);
  if (!resBody) {
    syncIssues.push("debounce not found in src/Relude_IO.res");
  } else {
    if (resBody.includes('\\"=="')) {
      syncIssues.push('debounce (.res) uses structural equality \\"==" instead of physical ===');
    }
    if (!resBody.includes("===")) {
      syncIssues.push("debounce (.res) does not use physical equality ===");
    }
  }

  const mjsBody = extractDebounceMjs(ioMjs);
  if (!mjsBody) {
    syncIssues.push("function debounce not found in src/Relude_IO.res.mjs");
  } else {
    if (mjsBody.includes("Primitive_object.equal")) {
      syncIssues.push("debounce (.res.mjs) calls Primitive_object.equal (throws on distinct Async closures)");
    }
    if (!mjsBody.includes("debouncedIO ===")) {
      syncIssues.push("debounce (.res.mjs) missing physical identity comparison `debouncedIO === ...`");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.{res,res.mjs} debounce uses physical === with zero Primitive_object.equal calls"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Debounce Equality Model Checks ===");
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
    totality_no_throw:
      "sat — counterexample: has_current=true, current_id != debounced_id throws Invalid_argument(\"equal: functional value\") under structural equality",
    exact_token_identity_match:
      "sat — counterexample: identical token ID failed to return shouldRunIO=true without throwing",
    superseding_token_rejection:
      "sat — counterexample: superseded token (current_id != debounced_id) throws Invalid_argument instead of returning shouldRunIO=false",
    none_state_rejection:
      "sat — counterexample: None state failed to return shouldRunIO=false without throwing",
    structural_vs_physical_divergence:
      "sat — unexpected counterexample in structural vs physical divergence proof",
  };

  const passDetails = {
    totality_no_throw:
      "unsat (PROVED for all symbolic states and token IDs: debounce identity check never throws)",
    exact_token_identity_match:
      "unsat (PROVED for all symbolic token IDs: Some(id) == Some(id) returns shouldRunIO=true without throwing)",
    superseding_token_rejection:
      "unsat (PROVED for all symbolic token IDs: Some(otherId) != Some(id) returns shouldRunIO=false without throwing)",
    none_state_rejection:
      "unsat (PROVED for all symbolic token IDs: None returns shouldRunIO=false without throwing)",
    structural_vs_physical_divergence:
      "unsat (PROVED for all distinct Async token IDs: structural equality throws while physical === returns false without throwing)",
  };

  const expectedChecks = [
    "totality_no_throw",
    "exact_token_identity_match",
    "superseding_token_rejection",
    "none_state_rejection",
    "structural_vs_physical_divergence",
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
// 3. Real-code runtime checks against compiled src/Relude_IO.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// 3.1 real_debounce_compiled_no_structural_equal
{
  const ioMjs = fs.readFileSync(ioMjsPath, "utf8");
  const mjsBody = extractDebounceMjs(ioMjs);
  const issues = [];

  if (!mjsBody) {
    issues.push("function debounce not found in src/Relude_IO.res.mjs");
  } else {
    if (mjsBody.includes("Primitive_object.equal")) {
      issues.push("compiled debounce still invokes Primitive_object.equal");
    }
    if (!mjsBody.includes("debouncedIO ===")) {
      issues.push("compiled debounce does not use `debouncedIO === ...`");
    }
  }

  record(
    "real",
    "real_debounce_compiled_no_structural_equal",
    issues.length === 0,
    issues.length === 0
      ? "compiled debounce in src/Relude_IO.res.mjs uses physical === and never calls Primitive_object.equal"
      : issues.join("; ")
  );
}

// 3.2 real_delay_physical_vs_structural_equality
{
  const issues = [];
  const d1 = IO.delay(100);
  const d2 = IO.delay(100);

  if (d1?.TAG !== "Async" || typeof d1?._0 !== "function") {
    issues.push(`expected IO.delay(100) to produce Async(fn), got ${JSON.stringify(d1)}`);
  }

  if ((d1 === d1) !== true) {
    issues.push("physical identity d1 === d1 must be true");
  }
  if ((d1 === d2) !== false) {
    issues.push("physical identity d1 === d2 must be false");
  }

  if (Primitive_object.equal(d1, d1) !== true) {
    issues.push("Primitive_object.equal(d1, d1) expected true via === fast-path");
  }

  let structuralThrew = false;
  let structuralErrMsg = "";
  try {
    Primitive_object.equal(d1, d2);
  } catch (err) {
    structuralThrew = true;
    structuralErrMsg = `${err?.RE_EXN_ID ?? err?.name}:${err?._1 ?? err?.message ?? ""}`;
  }

  if (!structuralThrew) {
    issues.push("expected Primitive_object.equal(d1, d2) to throw Invalid_argument on distinct Async closures");
  } else if (!structuralErrMsg.includes("Invalid_argument") || !structuralErrMsg.includes("functional value")) {
    issues.push(`unexpected error from Primitive_object.equal(d1, d2): ${structuralErrMsg}`);
  }

  record(
    "real",
    "real_delay_physical_vs_structural_equality",
    issues.length === 0,
    issues.length === 0
      ? `d1 === d1 is true, d1 === d2 is false (no throw), while Primitive_object.equal(d1, d2) throws ${structuralErrMsg}`
      : issues.join("; ")
  );
}

// 3.3 real_debounce_runs_cleanly_without_throw
{
  const issues = [];
  withMockedTimeouts((clock) => {
    let result = null;
    let thrown = null;
    try {
      const debounced = IO.debounce(false, 100, (x) => IO.pure(x * 2));
      const io = debounced(21);
      IO.unsafeRunAsync((res) => {
        result = res;
      }, io);
      clock.flushAll();
    } catch (err) {
      thrown = err;
    }

    if (thrown !== null) {
      issues.push(`debounce threw unexpectedly: ${thrown}`);
    } else if (result?.TAG !== "Ok" || result?._0 !== 42) {
      issues.push(`expected Ok(Some(42)) (TAG="Ok", _0=42), got ${JSON.stringify(result)}`);
    }
  });

  record(
    "real",
    "real_debounce_runs_cleanly_without_throw",
    issues.length === 0,
    issues.length === 0
      ? "IO.debounce(~immediate=false, ~intervalMs=100, x => IO.pure(x * 2))(21) completed with Ok(Some(42)) without throwing"
      : issues.join("; ")
  );
}

// 3.4 real_debounce_immediate_true_no_throw
{
  const issues = [];
  withMockedTimeouts((clock) => {
    let result = null;
    let thrown = null;
    try {
      const debounced = IO.debounce(true, 100, (x) => IO.pure(x + 1));
      const io = debounced(41);
      IO.unsafeRunAsync((res) => {
        result = res;
      }, io);
      clock.flushAll();
    } catch (err) {
      thrown = err;
    }

    if (thrown !== null) {
      issues.push(`debounce(~immediate=true) threw unexpectedly: ${thrown}`);
    } else if (result?.TAG !== "Ok" || result?._0 !== 42) {
      issues.push(`expected Ok(Some(42)) (TAG="Ok", _0=42), got ${JSON.stringify(result)}`);
    }
  });

  record(
    "real",
    "real_debounce_immediate_true_no_throw",
    issues.length === 0,
    issues.length === 0
      ? "IO.debounce(~immediate=true, ~intervalMs=100, x => IO.pure(x + 1))(41) completed with Ok(Some(42)) without throwing"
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
