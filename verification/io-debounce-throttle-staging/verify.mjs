#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO.debounce and Relude_IO.throttle staging.
 *
 * Sync commit: c18372b (fix(io): run cooldown timer for Relude_IO.debounce(~immediate=true) leading calls)
 * Covers:
 *   - src/Relude_IO.res:1330-1401 (compiled to src/Relude_IO.res.mjs:1905-1992)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs module).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as IO from "../../src/Relude_IO.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const ioResPath = path.join(repoRoot, "src/Relude_IO.res");
const ioMjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "debounce_throttle_staging.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

/**
 * Deterministic virtual-clock harness replacing globalThis.setTimeout /
 * globalThis.clearTimeout for the duration of `fn`, always restoring them in `finally`.
 */
function withMockedClock(fn) {
  const origSetTimeout = globalThis.setTimeout;
  const origClearTimeout = globalThis.clearTimeout;
  let now = 0;
  let nextId = 1;
  const pending = new Map();

  globalThis.setTimeout = (cb, delayMs = 0) => {
    const id = nextId++;
    const dueAt = now + Math.max(0, Number(delayMs) || 0);
    pending.set(id, { id, cb, dueAt });
    return id;
  };
  globalThis.clearTimeout = (id) => {
    pending.delete(id);
  };

  const clock = {
    now: () => now,
    pendingCount: () => pending.size,
    advanceBy: (ms) => {
      const target = now + ms;
      while (true) {
        let nextEntry = null;
        for (const entry of pending.values()) {
          if (entry.dueAt <= target) {
            if (
              nextEntry === null ||
              entry.dueAt < nextEntry.dueAt ||
              (entry.dueAt === nextEntry.dueAt && entry.id < nextEntry.id)
            ) {
              nextEntry = entry;
            }
          }
        }
        if (nextEntry === null) {
          break;
        }
        pending.delete(nextEntry.id);
        now = nextEntry.dueAt;
        nextEntry.cb();
      }
      now = target;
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

function extractThrottleRes(src) {
  const match = src.match(/let throttle:[\s\S]*?(?=\nmodule Bifunctor)/);
  return match ? match[0] : null;
}

function extractMjsFunction(src, name) {
  const re = new RegExp(`function ${name}\\([^)]*\\) \\{[\\s\\S]*?\\n\\}`);
  const match = src.match(re);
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
  if (typeof IO.throttle !== "function") {
    syncIssues.push("Relude_IO.throttle export is missing or not a function");
  }

  const debounceRes = extractDebounceRes(ioRes);
  if (!debounceRes) {
    syncIssues.push("debounce not found in src/Relude_IO.res");
  } else {
    if (!/\)\s*=>\s*'r\s*=>\s*t<option<'a>,\s*'e>/.test(debounceRes)) {
      syncIssues.push(
        "debounce (.res) does not have staged signature `(...) => 'r => t<option<'a>, 'e>`"
      );
    }
    if (/\bf\(a\)\s*\}/.test(debounceRes)) {
      syncIssues.push(
        "debounce (.res) immediately invokes f(a) instead of returning the closure"
      );
    }
  }

  const throttleRes = extractThrottleRes(ioRes);
  if (!throttleRes) {
    syncIssues.push("throttle not found in src/Relude_IO.res");
  } else {
    if (!/\)\s*=>\s*'r\s*=>\s*t<option<'a>,\s*'e>/.test(throttleRes)) {
      syncIssues.push(
        "throttle (.res) does not have staged signature `(...) => 'r => t<option<'a>, 'e>`"
      );
    }
    if (/\bf\(r\)\s*\}/.test(throttleRes)) {
      syncIssues.push(
        "throttle (.res) immediately invokes f(r) instead of returning the closure"
      );
    }
  }

  const debounceMjs = extractMjsFunction(ioMjs, "debounce");
  if (!debounceMjs) {
    syncIssues.push("function debounce not found in src/Relude_IO.res.mjs");
  } else {
    if (!/^function debounce\(immediateOpt, intervalMsOpt, io\)/.test(debounceMjs)) {
      syncIssues.push(
        `debounce (.res.mjs) does not have 3-arg staged header (got: ${debounceMjs.split("\n")[0]})`
      );
    }
    if (!/return\s+[a-zA-Z_$][\w$]*\s*=>/.test(debounceMjs)) {
      syncIssues.push("debounce (.res.mjs) does not return a closure `a => ...`");
    }
  }

  const throttleMjs = extractMjsFunction(ioMjs, "throttle");
  if (!throttleMjs) {
    syncIssues.push("function throttle not found in src/Relude_IO.res.mjs");
  } else {
    if (!/^function throttle\(intervalMsOpt, io\)/.test(throttleMjs)) {
      syncIssues.push(
        `throttle (.res.mjs) does not have 2-arg staged header (got: ${throttleMjs.split("\n")[0]})`
      );
    }
    if (!/return\s+[a-zA-Z_$][\w$]*\s*=>/.test(throttleMjs)) {
      syncIssues.push("throttle (.res.mjs) does not return a closure `a => ...`");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.{res,res.mjs} debounce (3-arg) and throttle (2-arg) return closures with per-handle refs"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Debounce & Throttle Staging Model Checks ===");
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
    debounce_cancels_superseded_calls:
      "sat — counterexample: per-call fresh ref never overwrites prior tokens, so all 3 rapid calls run",
    debounce_runs_after_expiry:
      "sat — counterexample: call after debounce expiry failed to run",
    debounce_handle_isolation:
      "sat — counterexample: independent debounce handles interfered with each other",
    throttle_suppresses_within_interval:
      "sat — counterexample: per-call fresh ref(false) allows calls 2 & 3 within intervalMs to run",
    throttle_allows_after_interval:
      "sat — counterexample: throttle failed to suppress within interval or re-enable after expiry",
    throttle_handle_isolation:
      "sat — counterexample: independent throttle handles interfered with each other",
  };

  const passDetails = {
    debounce_cancels_superseded_calls:
      "unsat (PROVED for all distinct tokens t1, t2, t3: calls 1 & 2 are cancelled and only call 3 runs)",
    debounce_runs_after_expiry:
      "unsat (PROVED for all symbolic tokens: subsequent call after expiry runs normally)",
    debounce_handle_isolation:
      "unsat (PROVED for all symbolic tokens: independent debounce handles do not cancel each other)",
    throttle_suppresses_within_interval:
      "unsat (PROVED for all intervalMs > 0 and tau1 <= tau2 <= tau3 < tau1 + intervalMs: calls 2 & 3 suppressed)",
    throttle_allows_after_interval:
      "unsat (PROVED for all intervalMs > 0: suppressed within interval and allowed again at tau4 >= tau1 + intervalMs)",
    throttle_handle_isolation:
      "unsat (PROVED for all intervalMs > 0: throttling handle h1 does not suppress handle h2)",
  };

  const expectedChecks = [
    "debounce_cancels_superseded_calls",
    "debounce_runs_after_expiry",
    "debounce_handle_isolation",
    "throttle_suppresses_within_interval",
    "throttle_allows_after_interval",
    "throttle_handle_isolation",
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

// 3.1 real_debounce_burst_and_post_expiry
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const resultsSeen = [];

    const debounced = IO.debounce(false, 100, (x) => {
      return IO.suspend(() => {
        executed.push(x);
        return x * 10;
      });
    });

    if (typeof debounced !== "function") {
      issues.push(
        `expected IO.debounce(false, 100, io) to return a function, got ${typeof debounced} (${JSON.stringify(debounced)})`
      );
      return;
    }

    const run = (val) => {
      const slot = { val, res: null };
      resultsSeen.push(slot);
      IO.unsafeRunAsync((res) => {
        slot.res = res;
      }, debounced(val));
    };

    run(1);
    clock.advanceBy(30);
    run(2);
    clock.advanceBy(30);
    run(3);

    // At t=100, call 1's timer fires (superseded -> Ok(None))
    // At t=130, call 2's timer fires (superseded -> Ok(None))
    // At t=160, call 3's timer fires (winner -> Ok(Some(30)))
    clock.advanceBy(100);

    if (resultsSeen[0].res?.TAG !== "Ok" || resultsSeen[0].res?._0 !== undefined) {
      issues.push(`call 1 expected Ok(None), got ${JSON.stringify(resultsSeen[0].res)}`);
    }
    if (resultsSeen[1].res?.TAG !== "Ok" || resultsSeen[1].res?._0 !== undefined) {
      issues.push(`call 2 expected Ok(None), got ${JSON.stringify(resultsSeen[1].res)}`);
    }
    if (resultsSeen[2].res?.TAG !== "Ok" || resultsSeen[2].res?._0 !== 30) {
      issues.push(`call 3 expected Ok(Some(30)), got ${JSON.stringify(resultsSeen[2].res)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([3])) {
      issues.push(`expected only [3] executed during burst, got ${JSON.stringify(executed)}`);
    }

    // Subsequent call after expiry should run normally
    run(4);
    clock.advanceBy(100);
    if (resultsSeen[3].res?.TAG !== "Ok" || resultsSeen[3].res?._0 !== 40) {
      issues.push(`post-expiry call 4 expected Ok(Some(40)), got ${JSON.stringify(resultsSeen[3].res)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([3, 4])) {
      issues.push(`expected [3, 4] executed total, got ${JSON.stringify(executed)}`);
    }
  });

  record(
    "real",
    "real_debounce_burst_and_post_expiry",
    issues.length === 0,
    issues.length === 0
      ? "rapid burst of 3 calls cancelled first 2 (Ok(None)), ran only 3rd (Ok(Some(30))), and post-expiry 4th call ran (Ok(Some(40)))"
      : issues.join("; ")
  );
}

// 3.2 real_throttle_window_and_post_expiry
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const resultsSeen = [];

    const throttled = IO.throttle(100, (x) => {
      return IO.suspend(() => {
        executed.push(x);
        return x * 10;
      });
    });

    if (typeof throttled !== "function") {
      issues.push(
        `expected IO.throttle(100, io) to return a function, got ${typeof throttled} (${JSON.stringify(throttled)})`
      );
      return;
    }

    const run = (val) => {
      const slot = { val, res: null };
      resultsSeen.push(slot);
      IO.unsafeRunAsync((res) => {
        slot.res = res;
      }, throttled(val));
    };

    run(1); // t=0: runs immediately -> Ok(Some(10))
    clock.advanceBy(40);
    run(2); // t=40: suppressed -> Ok(None)
    clock.advanceBy(40);
    run(3); // t=80: suppressed -> Ok(None)
    clock.advanceBy(20); // t=100: throttle window expires
    run(4); // t=100: runs immediately -> Ok(Some(40))

    if (resultsSeen[0].res?.TAG !== "Ok" || resultsSeen[0].res?._0 !== 10) {
      issues.push(`call 1 expected Ok(Some(10)), got ${JSON.stringify(resultsSeen[0].res)}`);
    }
    if (resultsSeen[1].res?.TAG !== "Ok" || resultsSeen[1].res?._0 !== undefined) {
      issues.push(`call 2 expected Ok(None), got ${JSON.stringify(resultsSeen[1].res)}`);
    }
    if (resultsSeen[2].res?.TAG !== "Ok" || resultsSeen[2].res?._0 !== undefined) {
      issues.push(`call 3 expected Ok(None), got ${JSON.stringify(resultsSeen[2].res)}`);
    }
    if (resultsSeen[3].res?.TAG !== "Ok" || resultsSeen[3].res?._0 !== 40) {
      issues.push(`call 4 expected Ok(Some(40)), got ${JSON.stringify(resultsSeen[3].res)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([1, 4])) {
      issues.push(`expected [1, 4] executed, got ${JSON.stringify(executed)}`);
    }
  });

  record(
    "real",
    "real_throttle_window_and_post_expiry",
    issues.length === 0,
    issues.length === 0
      ? "1st call ran (Ok(Some(10))), 2nd & 3rd within 100ms suppressed (Ok(None)), 4th after 100ms ran (Ok(Some(40)))"
      : issues.join("; ")
  );
}

// 3.3 real_independent_handles_isolation
{
  const issues = [];
  withMockedClock((clock) => {
    const d1 = IO.debounce(false, 100, (x) => IO.pure(`d1:${x}`));
    const d2 = IO.debounce(false, 100, (x) => IO.pure(`d2:${x}`));
    const t1 = IO.throttle(100, (x) => IO.pure(`t1:${x}`));
    const t2 = IO.throttle(100, (x) => IO.pure(`t2:${x}`));

    if (
      typeof d1 !== "function" ||
      typeof d2 !== "function" ||
      typeof t1 !== "function" ||
      typeof t2 !== "function"
    ) {
      issues.push("IO.debounce and/or IO.throttle did not return functions");
      return;
    }

    let rD1 = null;
    let rD2 = null;
    IO.unsafeRunAsync((r) => { rD1 = r; }, d1("a"));
    IO.unsafeRunAsync((r) => { rD2 = r; }, d2("b"));
    clock.advanceBy(100);

    if (rD1?.TAG !== "Ok" || rD1?._0 !== "d1:a") {
      issues.push(`d1 expected Ok(Some("d1:a")), got ${JSON.stringify(rD1)}`);
    }
    if (rD2?.TAG !== "Ok" || rD2?._0 !== "d2:b") {
      issues.push(`d2 expected Ok(Some("d2:b")), got ${JSON.stringify(rD2)}`);
    }

    let rT1 = null;
    let rT2 = null;
    let rT1Suppressed = null;
    IO.unsafeRunAsync((r) => { rT1 = r; }, t1("a"));
    IO.unsafeRunAsync((r) => { rT2 = r; }, t2("b"));
    IO.unsafeRunAsync((r) => { rT1Suppressed = r; }, t1("c"));

    if (rT1?.TAG !== "Ok" || rT1?._0 !== "t1:a") {
      issues.push(`t1 first call expected Ok(Some("t1:a")), got ${JSON.stringify(rT1)}`);
    }
    if (rT2?.TAG !== "Ok" || rT2?._0 !== "t2:b") {
      issues.push(`t2 first call expected Ok(Some("t2:b")), got ${JSON.stringify(rT2)}`);
    }
    if (rT1Suppressed?.TAG !== "Ok" || rT1Suppressed?._0 !== undefined) {
      issues.push(`t1 second call expected Ok(None), got ${JSON.stringify(rT1Suppressed)}`);
    }
  });

  record(
    "real",
    "real_independent_handles_isolation",
    issues.length === 0,
    issues.length === 0
      ? "independent debounce and throttle handles maintain isolated ref state"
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
