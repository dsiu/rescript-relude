#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Timer.repeatTimes interval state machine.
 *
 * Sync commit: 945ada1 (refactor(timer): use Relude_Option.forEach in repeatTimes cancel)
 * Covers:
 *   - src/Relude_Timer.res:28-48 (compiled to src/Relude_Timer.res.mjs:20-45)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs module).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Timer from "../../src/Relude_Timer.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const timerResPath = path.join(repoRoot, "src/Relude_Timer.res");
const timerMjsPath = path.join(repoRoot, "src/Relude_Timer.res.mjs");
const smtPath = path.join(__dirname, "repeat_times.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

/**
 * Deterministic mocked-interval harness replacing globalThis.setInterval / clearInterval
 * for the duration of `fn`, always restoring originals in `finally`.
 * Tracks active intervals, total setInterval/clearInterval calls, and redundant clears.
 */
function withMockedIntervals(fn) {
  const origSetInterval = globalThis.setInterval;
  const origClearInterval = globalThis.clearInterval;
  let nextId = 1;
  const active = new Map();
  let setIntervalCalls = 0;
  let clearIntervalCalls = 0;
  let redundantClearCalls = 0;

  globalThis.setInterval = (cb, delayMS) => {
    setIntervalCalls++;
    const id = nextId++;
    active.set(id, { cb, delayMS });
    return id;
  };
  globalThis.clearInterval = (id) => {
    clearIntervalCalls++;
    if (active.has(id)) {
      active.delete(id);
    } else {
      redundantClearCalls++;
    }
  };

  const clock = {
    activeCount: () => active.size,
    setIntervalCalls: () => setIntervalCalls,
    clearIntervalCalls: () => clearIntervalCalls,
    redundantClearCalls: () => redundantClearCalls,
    tick: () => {
      if (active.size === 0) return false;
      const [, entry] = active.entries().next().value;
      entry.cb();
      return true;
    },
    reset: () => {
      active.clear();
      setIntervalCalls = 0;
      clearIntervalCalls = 0;
      redundantClearCalls = 0;
    },
  };

  try {
    return fn(clock);
  } finally {
    globalThis.setInterval = origSetInterval;
    globalThis.clearInterval = origClearInterval;
  }
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const timerRes = fs.readFileSync(timerResPath, "utf8");
  const timerMjs = fs.readFileSync(timerMjsPath, "utf8");
  const syncIssues = [];

  if (typeof Timer.repeatTimes !== "function") {
    syncIssues.push("Relude_Timer.repeatTimes export is missing or not a function");
  }

  const rtRes = timerRes.match(/let repeatTimes = [\s\S]*$/);
  if (!rtRes) {
    syncIssues.push("repeatTimes not found in src/Relude_Timer.res");
  } else {
    const body = rtRes[0];
    if (!body.includes("switch times <= 0")) {
      syncIssues.push("repeatTimes (.res) missing `switch times <= 0` guard (update repeat_times.smt2!)");
    }
    if (!body.includes("Relude_Option.forEach(x => clearInterval(x), _)") || !body.includes("timerId := None")) {
      syncIssues.push("repeatTimes (.res) cancel() must clearInterval via Relude_Option.forEach and reset timerId := None");
    }
    const idxInc = body.indexOf("callCount := callCount.contents + 1");
    const idxCheck = body.indexOf("switch callCount.contents >= times");
    const idxF = body.indexOf("f()");
    if (idxInc === -1 || idxCheck === -1 || idxF === -1 || !(idxInc < idxCheck && idxCheck < idxF)) {
      syncIssues.push("repeatTimes (.res) callback must increment callCount and check >= times before calling f() (update repeat_times.smt2!)");
    }
  }

  const rtMjs = timerMjs.match(/function repeatTimes\([\s\S]*?\n\}/);
  if (!rtMjs) {
    syncIssues.push("repeatTimes not found in src/Relude_Timer.res.mjs");
  } else {
    const body = rtMjs[0];
    if (!body.includes("if (times <= 0)")) {
      syncIssues.push("repeatTimes (.res.mjs) missing `if (times <= 0)` guard");
    }
    if (!body.includes("clearInterval(") || !body.includes("timerId.contents = undefined;")) {
      syncIssues.push("repeatTimes (.res.mjs) cancel() missing clearInterval / timerId.contents = undefined");
    }
    const idxInc = body.indexOf("callCount.contents = callCount.contents + 1");
    const idxCheck = body.indexOf("if (callCount.contents >= times)");
    const idxF = body.indexOf("f();");
    if (idxInc === -1 || idxCheck === -1 || idxF === -1 || !(idxInc < idxCheck && idxCheck < idxF)) {
      syncIssues.push("repeatTimes (.res.mjs) callback does not match modeled callCount++ -> check/cancel -> f() order");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Timer.{res,res.mjs} matches modeled repeatTimes state machine"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 RepeatTimes State Machine Model Checks ===");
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
    non_positive_times_no_interval:
      "sat — counterexample: times <= 0 unconditionally schedules setInterval (at0=1); tick_normal invokes f() and callCount==times is never reached, leaking an infinite interval",
    positive_times_invocation_bound_and_termination:
      "sat — counterexample: times=1, tick_throw invokes f() (inv=1) before callCount++/cancel(), leaving at=1; next tick invokes f() a 2nd time (inv=2 > times=1)",
    cancel_coherence_and_idempotency:
      "sat — counterexample: cancel() calls clearInterval without resetting timerId := None (ht stays true while at=0), causing redundant clearInterval calls on repeated cancel()",
    normal_positive_exact_count:
      "sat — counterexample found in normal positive times trace (unexpected regression)",
  };

  const passDetails = {
    non_positive_times_no_interval:
      "unsat (PROVED for all symbolic times <= 0 over all 2-step traces: no interval scheduled, 0 invocations)",
    positive_times_invocation_bound_and_termination:
      "unsat (PROVED for all symbolic times >= 1 over all 4-step traces including throws and re-entrant cancel: inv <= times and inv == times => at == 0)",
    cancel_coherence_and_idempotency:
      "unsat (PROVED for all symbolic times over all 4-step traces: ht == (at == 1), 0 <= at <= 1, redundantClears == 0)",
    normal_positive_exact_count:
      "unsat (PROVED for all times in [1, 4]: 4 normal ticks invoke f() exactly times times and stop the interval)",
  };

  const expectedChecks = [
    "non_positive_times_no_interval",
    "positive_times_invocation_bound_and_termination",
    "cancel_coherence_and_idempotency",
    "normal_positive_exact_count",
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
// 3. Real-code mocked-interval checks
// ============================================================================
console.log("\n=== 3. Real-Code Mocked-Interval Checks ===");

// 3.1 real_normal_positive_times
{
  const issues = [];
  for (const times of [1, 2, 3, 5]) {
    withMockedIntervals((clock) => {
      let calls = 0;
      Timer.repeatTimes(50, times, () => {
        calls++;
      });
      if (clock.setIntervalCalls() !== 1 || clock.activeCount() !== 1) {
        issues.push(`times=${times}: expected 1 scheduled interval, got setIntervalCalls=${clock.setIntervalCalls()}, active=${clock.activeCount()}`);
        return;
      }
      for (let i = 0; i < times + 3; i++) {
        clock.tick();
      }
      if (calls !== times || clock.activeCount() !== 0) {
        issues.push(`times=${times}: after ${times + 3} ticks, calls=${calls} (expected ${times}), active=${clock.activeCount()} (expected 0)`);
      }
    });
  }
  record(
    "real",
    "real_normal_positive_times",
    issues.length === 0,
    issues.length === 0
      ? "times in {1, 2, 3, 5} each schedule 1 interval, invoke f() exactly times times, and clear the interval"
      : issues.join("; ")
  );
}

// 3.2 real_non_positive_times
{
  const issues = [];
  for (const times of [-10, -1, 0]) {
    withMockedIntervals((clock) => {
      let calls = 0;
      const cancel = Timer.repeatTimes(50, times, () => {
        calls++;
      });
      if (clock.setIntervalCalls() !== 0 || clock.activeCount() !== 0) {
        issues.push(`times=${times}: scheduled interval (setIntervalCalls=${clock.setIntervalCalls()}, active=${clock.activeCount()})`);
      }
      for (let i = 0; i < 5; i++) {
        clock.tick();
      }
      cancel();
      if (calls !== 0 || clock.activeCount() !== 0 || clock.clearIntervalCalls() !== 0) {
        issues.push(`times=${times}: after ticks+cancel, calls=${calls}, active=${clock.activeCount()}, clearIntervalCalls=${clock.clearIntervalCalls()}`);
      }
    });
  }
  record(
    "real",
    "real_non_positive_times",
    issues.length === 0,
    issues.length === 0
      ? "times in {-10, -1, 0} schedule 0 intervals, invoke f() 0 times, and return a no-op cancel()"
      : issues.join("; ")
  );
}

// 3.3 real_throw_bounds_and_cleanup
{
  const issues = [];

  // Sub-case A: times=1, f() throws on tick 1
  withMockedIntervals((clock) => {
    let calls = 0;
    Timer.repeatTimes(50, 1, () => {
      calls++;
      throw new Error("boom");
    });
    for (let i = 0; i < 3; i++) {
      try {
        clock.tick();
      } catch (_) {
        // expected
      }
    }
    if (calls !== 1 || clock.activeCount() !== 0) {
      issues.push(`times=1 throw: after 3 ticks, calls=${calls} (expected 1), active=${clock.activeCount()} (expected 0)`);
    }
  });

  // Sub-case B: times=3, f() throws on ticks 1 and 3
  withMockedIntervals((clock) => {
    let calls = 0;
    Timer.repeatTimes(50, 3, () => {
      calls++;
      if (calls === 1 || calls === 3) {
        throw new Error("boom");
      }
    });
    for (let i = 0; i < 6; i++) {
      try {
        clock.tick();
      } catch (_) {
        // expected
      }
    }
    if (calls !== 3 || clock.activeCount() !== 0) {
      issues.push(`times=3 throw on 1&3: after 6 ticks, calls=${calls} (expected 3), active=${clock.activeCount()} (expected 0)`);
    }
  });

  record(
    "real",
    "real_throw_bounds_and_cleanup",
    issues.length === 0,
    issues.length === 0
      ? "thrown callbacks still count toward times and clear the interval on the final allowed tick"
      : issues.join("; ")
  );
}

// 3.4 real_cancel_idempotency_and_reentrancy
{
  const issues = [];

  // Sub-case A: double cancel before any tick
  withMockedIntervals((clock) => {
    let calls = 0;
    const cancel = Timer.repeatTimes(50, 3, () => {
      calls++;
    });
    cancel();
    cancel();
    clock.tick();
    if (calls !== 0 || clock.activeCount() !== 0 || clock.clearIntervalCalls() !== 1 || clock.redundantClearCalls() !== 0) {
      issues.push(`double cancel: calls=${calls}, active=${clock.activeCount()}, clearCalls=${clock.clearIntervalCalls()}, redundantClears=${clock.redundantClearCalls()}`);
    }
  });

  // Sub-case B: cancel after natural completion
  withMockedIntervals((clock) => {
    let calls = 0;
    const cancel = Timer.repeatTimes(50, 2, () => {
      calls++;
    });
    clock.tick();
    clock.tick();
    cancel();
    if (calls !== 2 || clock.activeCount() !== 0 || clock.clearIntervalCalls() !== 1 || clock.redundantClearCalls() !== 0) {
      issues.push(`cancel after completion: calls=${calls}, active=${clock.activeCount()}, clearCalls=${clock.clearIntervalCalls()}, redundantClears=${clock.redundantClearCalls()}`);
    }
  });

  // Sub-case C: re-entrant cancel on tick 1 of times=3
  withMockedIntervals((clock) => {
    let calls = 0;
    let cancel = () => {};
    cancel = Timer.repeatTimes(50, 3, () => {
      calls++;
      if (calls === 1) {
        cancel();
      }
    });
    clock.tick();
    clock.tick();
    if (calls !== 1 || clock.activeCount() !== 0 || clock.clearIntervalCalls() !== 1 || clock.redundantClearCalls() !== 0) {
      issues.push(`reenter cancel tick 1/3: calls=${calls}, active=${clock.activeCount()}, clearCalls=${clock.clearIntervalCalls()}, redundantClears=${clock.redundantClearCalls()}`);
    }
  });

  // Sub-case D: re-entrant cancel on final tick (tick 2 of times=2)
  withMockedIntervals((clock) => {
    let calls = 0;
    let cancel = () => {};
    cancel = Timer.repeatTimes(50, 2, () => {
      calls++;
      if (calls === 2) {
        cancel();
      }
    });
    clock.tick();
    clock.tick();
    if (calls !== 2 || clock.activeCount() !== 0 || clock.clearIntervalCalls() !== 1 || clock.redundantClearCalls() !== 0) {
      issues.push(`reenter cancel tick 2/2: calls=${calls}, active=${clock.activeCount()}, clearCalls=${clock.clearIntervalCalls()}, redundantClears=${clock.redundantClearCalls()}`);
    }
  });

  record(
    "real",
    "real_cancel_idempotency_and_reentrancy",
    issues.length === 0,
    issues.length === 0
      ? "cancel() is idempotent across repeated calls, post-completion calls, and re-entrant calls inside f() (0 redundant clearInterval calls)"
      : issues.join("; ")
  );
}

// 3.5 real_state_space_exhaustive
{
  const actions = ["tick_normal", "tick_throw", "tick_reenter_cancel", "cancel"];
  const timesValues = [-1, 0, 1, 2, 3];
  let sequencesChecked = 0;
  let stepsChecked = 0;
  let failure = null;

  withMockedIntervals((clock) => {
    for (const times of timesValues) {
      if (failure) break;
      const maxCalls = Math.max(0, times);

      function explore(prefix) {
        if (failure) return;
        if (prefix.length === 4) {
          sequencesChecked++;
          clock.reset();
          let calls = 0;
          let nextMode = "tick_normal";
          let cancel = () => {};
          cancel = Timer.repeatTimes(50, times, () => {
            calls++;
            if (nextMode === "tick_throw") {
              throw new Error("boom");
            } else if (nextMode === "tick_reenter_cancel") {
              cancel();
            }
          });

          // Check initial state
          if (clock.activeCount() !== (times > 0 ? 1 : 0)) {
            failure = `times=${times} init: active=${clock.activeCount()} (expected ${times > 0 ? 1 : 0})`;
            return;
          }

          for (let i = 0; i < prefix.length; i++) {
            const act = prefix[i];
            if (act === "cancel") {
              cancel();
            } else {
              nextMode = act;
              try {
                clock.tick();
              } catch (_) {
                // expected for tick_throw
              }
            }
            stepsChecked++;
            const at = clock.activeCount();
            const rc = clock.redundantClearCalls();
            if (at < 0 || at > 1 || calls > maxCalls || rc !== 0 || (calls === maxCalls && at !== 0)) {
              failure = `times=${times} trace [${prefix.slice(0, i + 1).join(" -> ")}]: calls=${calls} (max ${maxCalls}), active=${at}, redundantClears=${rc}`;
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
    }
  });

  record(
    "real",
    "real_state_space_exhaustive",
    failure === null,
    failure ?? `all ${sequencesChecked} length-4 traces across times in {${timesValues.join(", ")}} (${stepsChecked} transitions) preserved 0 <= active <= 1, calls <= max(0, times), redundantClears === 0, and completion stops interval`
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
