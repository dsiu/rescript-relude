#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO.debounce(~immediate=true) cooldown timer.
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
import * as IO from "../../src/Relude_IO.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const ioResPath = path.join(repoRoot, "src/Relude_IO.res");
const ioMjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "debounce_immediate.smt2");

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

function extractDebounceMjs(src) {
  const match = src.match(/function debounce\([^)]*\) \{[\s\S]*?\n\}/);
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

  const debounceRes = extractDebounceRes(ioRes);
  if (!debounceRes) {
    syncIssues.push("debounce not found in src/Relude_IO.res");
  } else {
    if (!/startDebouncedIO\(\)->unsafeRunAsync\(ignore,\s*_\)/.test(debounceRes)) {
      syncIssues.push(
        "debounce (.res) leading branch does not run cooldown timer via `startDebouncedIO()->unsafeRunAsync(ignore, _)`"
      );
    }
    if (/immediatelyRanIO->Relude_Option_Base\.getOrElse\(debouncedIO,\s*_\)/.test(debounceRes)) {
      syncIssues.push(
        "debounce (.res) discards debouncedIO on leading calls via `immediatelyRanIO->getOrElse(debouncedIO, _)`"
      );
    }
  }

  const debounceMjs = extractDebounceMjs(ioMjs);
  if (!debounceMjs) {
    syncIssues.push("function debounce not found in src/Relude_IO.res.mjs");
  } else {
    if (!/unsafeRunAsync\(/.test(debounceMjs)) {
      syncIssues.push(
        "debounce (.res.mjs) does not call unsafeRunAsync to start the leading-edge cooldown timer"
      );
    }
    if (/Relude_Option_Base\.getOrElse\(debouncedIO,\s*immediatelyRanIO\)/.test(debounceMjs)) {
      syncIssues.push(
        "debounce (.res.mjs) still discards debouncedIO via Relude_Option_Base.getOrElse"
      );
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.{res,res.mjs} debounce runs cooldown timer via unsafeRunAsync on leading (true, None) calls"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Debounce Immediate Mode Model Checks ===");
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
    solo_leading_cooldown_liveness:
      "sat — counterexample: leading call discards debouncedIO (active_timer=false), leaving currentlyDebouncedIO stuck at Some(t1) so call 2 cannot fire immediately",
    leading_burst_trailing_and_post_burst_leading:
      "sat — counterexample: post-burst leading call 4 leaves currentlyDebouncedIO stuck at Some(t4) after timer drain",
    leading_cooldown_no_premature_clear:
      "sat — counterexample: leading cooldown prematurely cleared trailing call 2",
    bounded_trace_drain_recovers_to_none:
      "sat — counterexample: 1-call leading trace leaves currentlyDebouncedIO stuck at Some(t1) after all active timers drain",
    non_immediate_regression_safety:
      "sat — counterexample: non-immediate debounce semantics regressed",
  };

  const passDetails = {
    solo_leading_cooldown_liveness:
      "unsat (PROVED for all distinct tokens t1, t2: leading call cooldown resets to None and call 2 fires immediately)",
    leading_burst_trailing_and_post_burst_leading:
      "unsat (PROVED for all distinct t1..t4: leading fires, burst runs only final trailing, post-burst leading fires and recovers to None)",
    leading_cooldown_no_premature_clear:
      "unsat (PROVED for all distinct t1, t2: leading cooldown expiry does not clear superseding trailing call t2)",
    bounded_trace_drain_recovers_to_none:
      "unsat (PROVED over all symbolic 0..3-call traces: draining all scheduled timers always restores currentlyDebouncedIO to None)",
    non_immediate_regression_safety:
      "unsat (PROVED for all distinct t1, t2: immediate=false preserves trailing debounce semantics)",
  };

  const expectedChecks = [
    "solo_leading_cooldown_liveness",
    "leading_burst_trailing_and_post_burst_leading",
    "leading_cooldown_no_premature_clear",
    "bounded_trace_drain_recovers_to_none",
    "non_immediate_regression_safety",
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

// 3.1 real_solo_leading_recovers_after_interval
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const debounced = IO.debounce(true, 100, (x) =>
      IO.suspend(() => {
        executed.push(x);
        return x * 10;
      })
    );

    let r1 = null;
    IO.unsafeRunAsync((res) => { r1 = res; }, debounced(1));

    if (r1?.TAG !== "Ok" || r1?._0 !== 10) {
      issues.push(`call 1 expected immediate Ok(Some(10)), got ${JSON.stringify(r1)}`);
    }
    if (clock.pendingCount() !== 1) {
      issues.push(`expected 1 pending cooldown timer after call 1, got ${clock.pendingCount()}`);
    }

    // Advance past intervalMs with no intervening calls
    clock.advanceBy(100);
    if (clock.pendingCount() !== 0) {
      issues.push(`expected 0 pending timers after 100ms cooldown, got ${clock.pendingCount()}`);
    }

    // Call 2 after cooldown must fire immediately (synchronously, before advancing clock)
    let r2 = null;
    IO.unsafeRunAsync((res) => { r2 = res; }, debounced(2));

    if (r2?.TAG !== "Ok" || r2?._0 !== 20) {
      issues.push(`call 2 after cooldown expected immediate Ok(Some(20)), got ${JSON.stringify(r2)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([1, 2])) {
      issues.push(`expected executed [1, 2] immediately, got ${JSON.stringify(executed)}`);
    }

    clock.advanceBy(100);
  });

  record(
    "real",
    "real_solo_leading_recovers_after_interval",
    issues.length === 0,
    issues.length === 0
      ? "solo leading call 1 fired immediately, cooldown cleared ref after 100ms, and call 2 fired immediately"
      : issues.join("; ")
  );
}

// 3.2 real_leading_burst_and_post_burst_leading
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const debounced = IO.debounce(true, 100, (x) =>
      IO.suspend(() => {
        executed.push(x);
        return x * 10;
      })
    );

    let r1 = null;
    let r2 = null;
    let r3 = null;
    let r4 = null;
    let r5 = null;

    // t=0: Call 1 fires immediately
    IO.unsafeRunAsync((res) => { r1 = res; }, debounced(1));
    if (r1?.TAG !== "Ok" || r1?._0 !== 10) {
      issues.push(`call 1 expected immediate Ok(Some(10)), got ${JSON.stringify(r1)}`);
    }

    // t=30: Call 2 within intervalMs -> trailing
    clock.advanceBy(30);
    IO.unsafeRunAsync((res) => { r2 = res; }, debounced(2));
    if (r2 !== null) {
      issues.push(`call 2 should be delayed, but resolved immediately to ${JSON.stringify(r2)}`);
    }

    // t=60: Call 3 supersedes Call 2
    clock.advanceBy(30);
    IO.unsafeRunAsync((res) => { r3 = res; }, debounced(3));
    if (r3 !== null) {
      issues.push(`call 3 should be delayed, but resolved immediately to ${JSON.stringify(r3)}`);
    }

    // Advance 100ms (t=160): d1 expires at 100 (no-op), d2 at 130 (Ok(None)), d3 at 160 (Ok(Some(30)))
    clock.advanceBy(100);
    if (r2?.TAG !== "Ok" || r2?._0 !== undefined) {
      issues.push(`call 2 expected Ok(None), got ${JSON.stringify(r2)}`);
    }
    if (r3?.TAG !== "Ok" || r3?._0 !== 30) {
      issues.push(`call 3 expected Ok(Some(30)), got ${JSON.stringify(r3)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([1, 3])) {
      issues.push(`expected executed [1, 3] after burst, got ${JSON.stringify(executed)}`);
    }

    // t=160: Call 4 after burst completes -> fires immediately
    IO.unsafeRunAsync((res) => { r4 = res; }, debounced(4));
    if (r4?.TAG !== "Ok" || r4?._0 !== 40) {
      issues.push(`post-burst call 4 expected immediate Ok(Some(40)), got ${JSON.stringify(r4)}`);
    }

    // t=260: After Call 4's cooldown expires, Call 5 fires immediately too
    clock.advanceBy(100);
    IO.unsafeRunAsync((res) => { r5 = res; }, debounced(5));
    if (r5?.TAG !== "Ok" || r5?._0 !== 50) {
      issues.push(`post-cooldown call 5 expected immediate Ok(Some(50)), got ${JSON.stringify(r5)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([1, 3, 4, 5])) {
      issues.push(`expected executed [1, 3, 4, 5], got ${JSON.stringify(executed)}`);
    }
  });

  record(
    "real",
    "real_leading_burst_and_post_burst_leading",
    issues.length === 0,
    issues.length === 0
      ? "leading call 1 fired immediately, call 2 yielded Ok(None), call 3 ran after 100ms, calls 4 & 5 fired immediately"
      : issues.join("; ")
  );
}

// 3.3 real_leading_cooldown_does_not_clear_trailing
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const debounced = IO.debounce(true, 100, (x) =>
      IO.suspend(() => {
        executed.push(x);
        return x * 10;
      })
    );

    let r1 = null;
    let r2 = null;
    let r3 = null;

    // t=0: leading call 1
    IO.unsafeRunAsync((res) => { r1 = res; }, debounced(1));
    // t=50: trailing call 2
    clock.advanceBy(50);
    IO.unsafeRunAsync((res) => { r2 = res; }, debounced(2));

    // t=100: call 1's cooldown expires; must NOT clear call 2
    clock.advanceBy(50);
    if (r2 !== null) {
      issues.push(`call 2 should still be pending at t=100, got ${JSON.stringify(r2)}`);
    }

    // t=150: call 2 fires
    clock.advanceBy(50);
    if (r1?.TAG !== "Ok" || r1?._0 !== 10) {
      issues.push(`call 1 expected Ok(Some(10)), got ${JSON.stringify(r1)}`);
    }
    if (r2?.TAG !== "Ok" || r2?._0 !== 20) {
      issues.push(`call 2 expected Ok(Some(20)), got ${JSON.stringify(r2)}`);
    }

    // t=150: call 3 fires immediately
    IO.unsafeRunAsync((res) => { r3 = res; }, debounced(3));
    if (r3?.TAG !== "Ok" || r3?._0 !== 30) {
      issues.push(`call 3 expected immediate Ok(Some(30)), got ${JSON.stringify(r3)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([1, 2, 3])) {
      issues.push(`expected executed [1, 2, 3], got ${JSON.stringify(executed)}`);
    }
  });

  record(
    "real",
    "real_leading_cooldown_does_not_clear_trailing",
    issues.length === 0,
    issues.length === 0
      ? "leading cooldown expiry at t=100 did not prematurely clear trailing call 2 (fired at t=150), and call 3 fired immediately"
      : issues.join("; ")
  );
}

// 3.4 real_non_immediate_regression
{
  const issues = [];
  withMockedClock((clock) => {
    const executed = [];
    const debounced = IO.debounce(false, 100, (x) =>
      IO.suspend(() => {
        executed.push(x);
        return x * 10;
      })
    );

    let r1 = null;
    let r2 = null;
    let r3 = null;

    IO.unsafeRunAsync((res) => { r1 = res; }, debounced(1));
    if (r1 !== null) {
      issues.push(`non-immediate call 1 should not run synchronously, got ${JSON.stringify(r1)}`);
    }
    clock.advanceBy(40);
    IO.unsafeRunAsync((res) => { r2 = res; }, debounced(2));
    clock.advanceBy(100);

    if (r1?.TAG !== "Ok" || r1?._0 !== undefined) {
      issues.push(`non-immediate call 1 expected Ok(None), got ${JSON.stringify(r1)}`);
    }
    if (r2?.TAG !== "Ok" || r2?._0 !== 20) {
      issues.push(`non-immediate call 2 expected Ok(Some(20)), got ${JSON.stringify(r2)}`);
    }

    IO.unsafeRunAsync((res) => { r3 = res; }, debounced(3));
    clock.advanceBy(100);
    if (r3?.TAG !== "Ok" || r3?._0 !== 30) {
      issues.push(`non-immediate call 3 expected Ok(Some(30)), got ${JSON.stringify(r3)}`);
    }
    if (JSON.stringify(executed) !== JSON.stringify([2, 3])) {
      issues.push(`expected executed [2, 3], got ${JSON.stringify(executed)}`);
    }
  });

  record(
    "real",
    "real_non_immediate_regression",
    issues.length === 0,
    issues.length === 0
      ? "immediate=false preserves trailing debounce semantics (superseded Ok(None), latest Ok(Some))"
      : issues.join("; ")
  );
}

// 3.5 real_exhaustive_small_trace_recovery
{
  const issues = [];
  const actions = ["call", "adv40", "adv100"];
  let tracesTested = 0;

  function generateTraces(maxLen) {
    const all = [];
    function rec(prefix, targetLen) {
      if (prefix.length === targetLen) {
        all.push(prefix);
        return;
      }
      for (const act of actions) {
        rec([...prefix, act], targetLen);
      }
    }
    for (let len = 1; len <= maxLen; len++) {
      rec([], len);
    }
    return all;
  }

  const traces = generateTraces(4); // 3 + 9 + 27 + 81 = 120 traces
  for (const trace of traces) {
    tracesTested++;
    withMockedClock((clock) => {
      let nextVal = 1;
      const debounced = IO.debounce(true, 100, (x) => IO.pure(x));

      for (const act of trace) {
        if (act === "call") {
          IO.unsafeRunAsync(() => {}, debounced(nextVal++));
        } else if (act === "adv40") {
          clock.advanceBy(40);
        } else if (act === "adv100") {
          clock.advanceBy(100);
        }
      }

      // Drain all remaining scheduled timers
      clock.advanceBy(100);

      // Probe call must fire immediately (synchronously) — proves currentlyDebouncedIO === None
      let probeRes = null;
      const probeVal = nextVal++;
      IO.unsafeRunAsync((res) => { probeRes = res; }, debounced(probeVal));
      if (probeRes?.TAG !== "Ok" || probeRes?._0 !== probeVal) {
        if (issues.length < 3) {
          issues.push(
            `trace [${trace.join(", ")}] locked up: post-drain probe got ${JSON.stringify(probeRes)}`
          );
        }
      }
    });
  }

  record(
    "real",
    "real_exhaustive_small_trace_recovery",
    issues.length === 0,
    issues.length === 0
      ? `all ${tracesTested} exhaustive traces (length 1..4) recovered to None after timer drain and fired probe immediately`
      : `${issues.join("; ")} (tested ${tracesTested} traces)`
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
