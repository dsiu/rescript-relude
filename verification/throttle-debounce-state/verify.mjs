#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Throttle and Relude_Debounce timer state machines.
 *
 * Sync commit: dd801b0 (fix(timers): fix Throttle and Debounce timer state coherence and re-entrancy)
 * Covers:
 *   - src/Relude_Throttle.res:22-51 (compiled to src/Relude_Throttle.res.mjs:6-46)
 *   - src/Relude_Debounce.res:43-77 (compiled to src/Relude_Debounce.res.mjs:6-47)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Throttle from "../../src/Relude_Throttle.res.mjs";
import * as Debounce from "../../src/Relude_Debounce.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const throttleResPath = path.join(repoRoot, "src/Relude_Throttle.res");
const throttleMjsPath = path.join(repoRoot, "src/Relude_Throttle.res.mjs");
const debounceResPath = path.join(repoRoot, "src/Relude_Debounce.res");
const debounceMjsPath = path.join(repoRoot, "src/Relude_Debounce.res.mjs");
const smtPath = path.join(__dirname, "timer_state.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

/**
 * Deterministic mocked-clock harness replacing globalThis.setTimeout / clearTimeout
 * for the duration of `fn`, always restoring originals in `finally`.
 */
function withMockedTimers(fn) {
  const origSetTimeout = globalThis.setTimeout;
  const origClearTimeout = globalThis.clearTimeout;
  let nextId = 1;
  const active = new Map();

  globalThis.setTimeout = (cb, delayMS) => {
    const id = nextId++;
    active.set(id, { cb, delayMS });
    return id;
  };
  globalThis.clearTimeout = (id) => {
    active.delete(id);
  };

  const clock = {
    activeCount: () => active.size,
    fireOldest: () => {
      if (active.size === 0) return false;
      const [id, entry] = active.entries().next().value;
      active.delete(id);
      entry.cb();
      return true;
    },
    reset: () => {
      active.clear();
    },
  };

  try {
    return fn(clock);
  } finally {
    globalThis.setTimeout = origSetTimeout;
    globalThis.clearTimeout = origClearTimeout;
  }
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const throttleRes = fs.readFileSync(throttleResPath, "utf8");
  const throttleMjs = fs.readFileSync(throttleMjsPath, "utf8");
  const debounceRes = fs.readFileSync(debounceResPath, "utf8");
  const debounceMjs = fs.readFileSync(debounceMjsPath, "utf8");

  const syncIssues = [];

  // Export checks
  if (typeof Throttle.throttle !== "function") {
    syncIssues.push("Relude_Throttle.throttle export is missing or not a function");
  }
  if (typeof Debounce.debounce !== "function") {
    syncIssues.push("Relude_Debounce.debounce export is missing or not a function");
  }

  // Throttle .res checks
  if (throttleRes.includes("let isThrottled = ref(false)")) {
    syncIssues.push("Throttle (.res) still declares a separate `let isThrottled = ref(false)`");
  }
  if (!throttleRes.includes("let isThrottled = () => timerId.contents->Relude_Option.isSome")) {
    syncIssues.push("Throttle.isThrottled (.res) must derive from `timerId.contents->Relude_Option.isSome`");
  }

  const thCancelRes = throttleRes.match(/let cancel = \(\) => \{[\s\S]*?\n  \}/);
  if (!thCancelRes) {
    syncIssues.push("Throttle.cancel not found in src/Relude_Throttle.res");
  } else {
    if (!thCancelRes[0].includes("clearTimeout(timerId)") || !thCancelRes[0].includes("timerId := None")) {
      syncIssues.push("Throttle.cancel (.res) missing clearTimeout / timerId := None");
    }
  }

  const thAttemptRes = throttleRes.match(/let attempt = \(\) =>[\s\S]*?\n  let isThrottled/);
  if (!thAttemptRes) {
    syncIssues.push("Throttle.attempt not found in src/Relude_Throttle.res");
  } else {
    const body = thAttemptRes[0];
    if (!body.includes("switch timerId.contents")) {
      syncIssues.push("Throttle.attempt (.res) missing `switch timerId.contents`");
    }
    const idxSetTimeout = body.indexOf("timerId := Some(setTimeout(");
    const idxCallF = body.indexOf("f()");
    if (idxSetTimeout === -1 || idxCallF === -1) {
      syncIssues.push("Throttle.attempt (.res) missing expected setTimeout / f() sequence");
    } else if (!(idxSetTimeout < idxCallF)) {
      syncIssues.push("Throttle.attempt (.res) must arm setTimeout before calling f() (update timer_state.smt2!)");
    }
  }

  const thThrottledRes = throttleRes.match(/let throttled = \(\) =>[\s\S]*?\n  \{f: throttled/);
  if (!thThrottledRes || !thThrottledRes[0].includes("switch doLeading.contents")) {
    syncIssues.push("Throttle.throttled (.res) missing `switch doLeading.contents`");
  }

  // Throttle .res.mjs checks
  if (throttleMjs.includes("let isThrottled = {")) {
    syncIssues.push("Throttle (.res.mjs) still allocates a separate `isThrottled` ref");
  }
  if (!throttleMjs.includes("let isThrottled = () => Relude_Option.isSome(timerId.contents);")) {
    syncIssues.push("Throttle.isThrottled (.res.mjs) does not derive from Relude_Option.isSome(timerId.contents)");
  }

  const thCancelMjs = throttleMjs.match(/let cancel = \(\) => \{[\s\S]*?\n  \};/);
  if (!thCancelMjs) {
    syncIssues.push("Throttle.cancel not found in src/Relude_Throttle.res.mjs");
  } else if (!thCancelMjs[0].includes("clearTimeout(timerId)") || !thCancelMjs[0].includes("timerId.contents = undefined;")) {
    syncIssues.push("Throttle.cancel (.res.mjs) missing clearTimeout / timerId.contents = undefined");
  }

  const thAttemptMjs = throttleMjs.match(/let attempt = \(\) => \{[\s\S]*?\n  \};/);
  if (!thAttemptMjs) {
    syncIssues.push("Throttle.attempt not found in src/Relude_Throttle.res.mjs");
  } else {
    const body = thAttemptMjs[0];
    const idxSetTimeout = body.indexOf("setTimeout(");
    const idxCallF = body.indexOf("f();");
    if (idxSetTimeout === -1 || idxCallF === -1 || !(idxSetTimeout < idxCallF)) {
      syncIssues.push("Throttle.attempt (.res.mjs) does not match modeled setTimeout -> f() order");
    }
  }

  // Debounce .res checks
  const dbScheduleRes = debounceRes.match(/let schedule = \(\) => \{[\s\S]*?\n  \}/);
  if (!dbScheduleRes) {
    syncIssues.push("Debounce.schedule not found in src/Relude_Debounce.res");
  } else {
    const body = dbScheduleRes[0];
    const idxClearRef = body.indexOf("timerId := None");
    const idxCallF = body.indexOf("f()");
    if (idxClearRef === -1 || idxCallF === -1) {
      syncIssues.push("Debounce.schedule (.res) missing expected timerId := None / f() in setTimeout callback");
    } else if (!(idxClearRef < idxCallF)) {
      syncIssues.push("Debounce.schedule (.res) must clear timerId := None before calling f() (update timer_state.smt2!)");
    }
  }

  const dbDebouncedRes = debounceRes.match(/let debounced = \(\) =>[\s\S]*?\n  \{f: debounced/);
  if (!dbDebouncedRes || !dbDebouncedRes[0].includes("switch doLeading.contents")) {
    syncIssues.push("Debounce.debounced (.res) missing `switch doLeading.contents`");
  }

  // Debounce .res.mjs checks
  const dbScheduleMjs = debounceMjs.match(/let schedule = \(\) => \{[\s\S]*?\n  \};/);
  if (!dbScheduleMjs) {
    syncIssues.push("Debounce.schedule not found in src/Relude_Debounce.res.mjs");
  } else {
    const body = dbScheduleMjs[0];
    const idxClearRef = body.indexOf("timerId.contents = undefined;");
    const idxCallF = body.indexOf("f();");
    if (idxClearRef === -1 || idxCallF === -1 || !(idxClearRef < idxCallF)) {
      syncIssues.push("Debounce.schedule (.res.mjs) does not match modeled timerId = undefined -> f() order");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Throttle.{res,res.mjs} and src/Relude_Debounce.{res,res.mjs} match modeled timer state machines"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Timer State Machine Model Checks ===");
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
    throttle_coherence_after_cancel:
      "sat — counterexample: call_normal -> cancel leaves isThrottled=true with activeTimers=0 (cancel clears timerId but not isThrottled, permanently bricking the throttle handle)",
    throttle_exception_and_reenter_safety:
      "sat — counterexample: call_throw leaves isThrottled=true with activeTimers=0 (f() throws before setTimeout is armed); call_reenter_cancel still arms setTimeout after f() called cancel()",
    debounce_normal_coherence:
      "sat — counterexample found in normal debounce trace (unexpected regression)",
    debounce_reenter_and_throw_safety:
      "sat — counterexample: call -> timer_fire_reenter_call overwrites new timerId with None leaving hasTimerRef=false, activeTimers=1 (uncancellable leaked timer); call -> timer_fire_throw leaves hasTimerRef=true, activeTimers=0",
  };

  const passDetails = {
    throttle_coherence_after_cancel:
      "unsat (PROVED over all 2-step {call_normal, cancel, timer_fire} traces)",
    throttle_exception_and_reenter_safety:
      "unsat (PROVED over all 2-step traces including call_throw and call_reenter_cancel)",
    debounce_normal_coherence:
      "unsat (PROVED over all 3-step {call, cancel, flush, timer_fire_normal} traces)",
    debounce_reenter_and_throw_safety:
      "unsat (PROVED over all 3-step traces including timer_fire_reenter_call and timer_fire_throw)",
  };

  const expectedChecks = [
    "throttle_coherence_after_cancel",
    "throttle_exception_and_reenter_safety",
    "debounce_normal_coherence",
    "debounce_reenter_and_throw_safety",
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
// 3. Real-code mocked-clock state-space explorer
// ============================================================================
console.log("\n=== 3. Real-Code Mocked-Clock State-Space Checks ===");

// 3.1 real_throttle_normal_liveness
{
  const actions = ["call", "timer_fire"];
  let sequencesChecked = 0;
  let stepsChecked = 0;
  let failure = null;

  withMockedTimers((clock) => {
    function explore(prefix) {
      if (failure) return;
      if (prefix.length === 4) {
        sequencesChecked++;
        clock.reset();
        let calls = 0;
        const t = Throttle.throttle(100, false, () => {
          calls++;
        });
        for (let i = 0; i < prefix.length; i++) {
          const act = prefix[i];
          if (act === "call") {
            t.f();
          } else {
            clock.fireOldest();
          }
          stepsChecked++;
          const th = t.isThrottled();
          const at = clock.activeCount();
          if (th !== (at === 1) || at > 1) {
            failure = `trace [${prefix.slice(0, i + 1).join(" -> ")}]: isThrottled()=${th}, activeTimers=${at}, calls=${calls}`;
            return;
          }
        }
        return;
      }
      for (const act of actions) {
        explore([...prefix, act]);
      }
    }
    explore([]);
  });

  record(
    "real",
    "real_throttle_normal_liveness",
    failure === null,
    failure ?? `all ${sequencesChecked} length-4 {call, timer_fire} sequences (${stepsChecked} transitions) preserved isThrottled === (activeTimers === 1) && activeTimers <= 1`
  );
}

// 3.2 real_throttle_cancel_coherence
{
  const failure = withMockedTimers((clock) => {
    let calls = 0;
    const t = Throttle.throttle(100, false, () => {
      calls++;
    });

    t.f();
    if (calls !== 1 || !t.isThrottled() || clock.activeCount() !== 1) {
      return `after initial call: calls=${calls}, isThrottled()=${t.isThrottled()}, activeTimers=${clock.activeCount()}`;
    }

    t.cancel();
    const afterCancelTh = t.isThrottled();
    const afterCancelAt = clock.activeCount();

    t.f();
    const afterSecondCallCount = calls;
    const afterSecondCallTh = t.isThrottled();
    const afterSecondCallAt = clock.activeCount();

    if (afterCancelTh !== false || afterCancelAt !== 0 || afterSecondCallCount !== 2 || afterSecondCallTh !== true || afterSecondCallAt !== 1) {
      return `call -> cancel -> call: after cancel isThrottled()=${afterCancelTh}, activeTimers=${afterCancelAt}; after 2nd call calls=${afterSecondCallCount} (expected 2), isThrottled()=${afterSecondCallTh}, activeTimers=${afterSecondCallAt}`;
    }
    return null;
  });

  record(
    "real",
    "real_throttle_cancel_coherence",
    failure === null,
    failure ?? "call -> cancel resets isThrottled()=false, activeTimers=0, and allows next call to execute f()"
  );
}

// 3.3 real_throttle_throw_and_reenter
{
  const issues = [];

  // Sub-case A: f() throws
  withMockedTimers((clock) => {
    let calls = 0;
    let shouldThrow = true;
    const t = Throttle.throttle(100, false, () => {
      calls++;
      if (shouldThrow) {
        throw new Error("boom");
      }
    });

    try {
      t.f();
    } catch (_) {
      // expected
    }

    const thAfterThrow = t.isThrottled();
    const atAfterThrow = clock.activeCount();
    if (thAfterThrow !== (atAfterThrow === 1) || atAfterThrow > 1) {
      issues.push(
        `throw: after f() threw, isThrottled()=${thAfterThrow}, activeTimers=${atAfterThrow}`
      );
    }

    // Drain any armed timer (simulating delayMS elapsing), then try calling again
    while (clock.activeCount() > 0) {
      clock.fireOldest();
    }
    shouldThrow = false;
    t.f();
    if (calls !== 2) {
      issues.push(
        `throw: handle permanently bricked after delayMS (calls=${calls}, expected 2, isThrottled()=${t.isThrottled()})`
      );
    }
  });

  // Sub-case B: f() re-entrantly calls cancel()
  withMockedTimers((clock) => {
    let calls = 0;
    let t = null;
    t = Throttle.throttle(100, false, () => {
      calls++;
      if (calls === 1) {
        t.cancel();
      }
    });

    t.f();
    const thAfterReenter = t.isThrottled();
    const atAfterReenter = clock.activeCount();
    if (thAfterReenter !== false || atAfterReenter !== 0) {
      issues.push(
        `reenter_cancel: after f() called cancel(), isThrottled()=${thAfterReenter} (expected false), activeTimers=${atAfterReenter} (expected 0)`
      );
    }

    t.f();
    if (calls !== 2) {
      issues.push(
        `reenter_cancel: handle blocked after re-entrant cancel() (calls=${calls}, expected 2)`
      );
    }
  });

  record(
    "real",
    "real_throttle_throw_and_reenter",
    issues.length === 0,
    issues.length === 0
      ? "throttle remains coherent and unbricked after f() throws and after f() re-entrantly calls cancel()"
      : issues.join("; ")
  );
}

// 3.4 real_debounce_normal_coherence
{
  const actions = ["call", "cancel", "flush", "timer_fire"];
  let sequencesChecked = 0;
  let stepsChecked = 0;
  let failure = null;

  withMockedTimers((clock) => {
    function explore(prefix) {
      if (failure) return;
      if (prefix.length === 4) {
        sequencesChecked++;
        clock.reset();
        let calls = 0;
        const d = Debounce.debounce(100, false, () => {
          calls++;
        });
        for (let i = 0; i < prefix.length; i++) {
          const act = prefix[i];
          if (act === "call") {
            d.f();
          } else if (act === "cancel") {
            d.cancel();
          } else if (act === "flush") {
            d.flush();
          } else {
            clock.fireOldest();
          }
          stepsChecked++;
          const sched = d.isScheduled();
          const at = clock.activeCount();
          if (sched !== (at === 1) || at > 1) {
            failure = `trace [${prefix.slice(0, i + 1).join(" -> ")}]: isScheduled()=${sched}, activeTimers=${at}, calls=${calls}`;
            return;
          }
        }
        return;
      }
      for (const act of actions) {
        explore([...prefix, act]);
      }
    }
    explore([]);
  });

  record(
    "real",
    "real_debounce_normal_coherence",
    failure === null,
    failure ?? `all ${sequencesChecked} length-4 {call, cancel, flush, timer_fire} sequences (${stepsChecked} transitions) preserved isScheduled === (activeTimers === 1) && activeTimers <= 1`
  );
}

// 3.5 real_debounce_reenter_and_throw
{
  const issues = [];

  // Sub-case A: f() re-entrantly calls debounced.f() inside timer callback
  withMockedTimers((clock) => {
    let calls = 0;
    let d = null;
    d = Debounce.debounce(100, false, () => {
      calls++;
      if (calls === 1) {
        d.f();
      }
    });

    d.f();
    clock.fireOldest();

    const schedAfterFire = d.isScheduled();
    const atAfterFire = clock.activeCount();
    if (schedAfterFire !== (atAfterFire === 1) || atAfterFire > 1) {
      issues.push(
        `reenter_call: after timer callback re-entered debounced.f(), isScheduled()=${schedAfterFire}, activeTimers=${atAfterFire}`
      );
    }

    d.cancel();
    const schedAfterCancel = d.isScheduled();
    const atAfterCancel = clock.activeCount();
    if (schedAfterCancel !== false || atAfterCancel !== 0) {
      issues.push(
        `reenter_call: after cancel(), isScheduled()=${schedAfterCancel}, activeTimers=${atAfterCancel} (uncancellable leaked timer)`
      );
    }
  });

  // Sub-case B: f() throws inside timer callback
  withMockedTimers((clock) => {
    const d = Debounce.debounce(100, false, () => {
      throw new Error("boom");
    });

    d.f();
    try {
      clock.fireOldest();
    } catch (_) {
      // expected
    }

    const schedAfterThrow = d.isScheduled();
    const atAfterThrow = clock.activeCount();
    if (schedAfterThrow !== (atAfterThrow === 1) || atAfterThrow !== 0) {
      issues.push(
        `timer_throw: after f() threw in timer callback, isScheduled()=${schedAfterThrow} (expected false), activeTimers=${atAfterThrow} (expected 0)`
      );
    }
  });

  record(
    "real",
    "real_debounce_reenter_and_throw",
    issues.length === 0,
    issues.length === 0
      ? "debounce preserves isScheduled === (activeTimers === 1) and cancel() clears all timers after re-entrant call and thrown callback"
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
