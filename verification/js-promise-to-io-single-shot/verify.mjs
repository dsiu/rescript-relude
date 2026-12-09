#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Js_Promise.toIO and toIOLazy single-shot onDone contract.
 *
 * Sync commit: 9bf4619 (fix(js-promise): guarantee single-shot onDone in toIO and toIOLazy)
 * Covers: src/js/Relude_Js_Promise.res:12-32 (compiled to src/js/Relude_Js_Promise.res.mjs)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as IO from "../../src/Relude_IO.res.mjs";
import * as RPromise from "../../src/js/Relude_Js_Promise.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const resPath = path.join(repoRoot, "src/js/Relude_Js_Promise.res");
const mjsPath = path.join(repoRoot, "src/js/Relude_Js_Promise.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function flushMicrotasks() {
  return new Promise((resolve) => setTimeout(resolve, 15));
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");
  const syncIssues = [];

  const requiredExports = [
    "toIO",
    "toIOLazy",
    "fromIOWithResult",
    "fromIO",
    "fromIOExn",
    "fromIOJsExn",
  ];
  const missingExports = requiredExports.filter((fn) => typeof RPromise[fn] !== "function");
  if (missingExports.length > 0) {
    syncIssues.push(`missing JS exports in Relude_Js_Promise.res.mjs: ${missingExports.join(", ")}`);
  }

  const toIORes = resSrc.match(/let toIO:[\s\S]*?(?=\n@ocaml\.doc|\nlet toIOLazy)/);
  const toIOLazyRes = resSrc.match(/let toIOLazy:[\s\S]*?(?=\n\/\/|\n@ocaml\.doc|\nlet from)/);

  if (
    !toIORes ||
    !toIORes[0].includes("let settled = ref(false)") ||
    !toIORes[0].includes("switch settled.contents") ||
    !toIORes[0].includes("settled := true") ||
    !toIORes[0].includes("Promise.resolve(onDone(result))") ||
    !toIORes[0].includes("Promise.then(v => finish(Ok(v)))") ||
    !toIORes[0].includes("Promise.catch(e => finish(Error(e)))")
  ) {
    syncIssues.push("toIO (.res) no longer matches modeled settled-guarded .then/.catch chain (update model.smt2!)");
  }

  if (
    !toIOLazyRes ||
    !toIOLazyRes[0].includes("Relude_IO.suspendIO(() => runPromise()->toIO)")
  ) {
    syncIssues.push("toIOLazy (.res) no longer delegates to Relude_IO.suspendIO(() => runPromise()->toIO)");
  }

  const toIOMjs = mjsSrc.match(/function toIO\([\s\S]*?\n\}/);
  const toIOLazyMjs = mjsSrc.match(/function toIOLazy\([\s\S]*?\n\}/);

  if (
    !toIOMjs ||
    !toIOMjs[0].includes("if (settled.contents)") ||
    !toIOMjs[0].includes("settled.contents = true;") ||
    !toIOMjs[0].includes("Stdlib_Promise.$$catch(promise.then(")
  ) {
    syncIssues.push("compiled toIO (.res.mjs) missing modeled settled guard or .then/.catch chain");
  }
  if (!toIOLazyMjs || !toIOLazyMjs[0].includes("Relude_IO.suspendIO(() => toIO(runPromise()))")) {
    syncIssues.push("compiled toIOLazy (.res.mjs) missing Relude_IO.suspendIO delegation to toIO");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/js/Relude_Js_Promise.{res,res.mjs} matches modeled settled-guarded toIO and suspended toIOLazy"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Single-Shot Model Checks ===");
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
    single_shot_at_most_once:
      "sat — counterexample: outcome=0 (resolve), ok_throws=true => .then calls onDone(Ok(v)) (ok_calls=1) and rejects; .catch intercepts and calls onDone(Error(e)) (err_calls=1), total=2 > 1",
    mutually_exclusive_ok_error:
      "sat — counterexample: outcome=0 (resolve), ok_throws=true => both ok_calls2=1 and err_calls2=1",
    exact_outcome_delivery:
      "sat — counterexample: outcome=0 (resolve), ok_throws=true => err_calls2=1 (expected 0)",
    non_throwing_exact_once:
      "sat — unexpected counterexample for non-throwing onDone",
    no_unhandled_rejection_on_ok_throw:
      "sat — counterexample: outcome=0, ok_throws=true, err_throws=true => .catch invokes onDone(Error(e)) which throws, rejecting the .catch promise",
  };

  const passDetails = {
    single_shot_at_most_once:
      "unsat (PROVED for all outcome x ok_throws x err_throws: ok_calls + err_calls <= 1)",
    mutually_exclusive_ok_error:
      "unsat (PROVED for all outcome x ok_throws x err_throws: never both Ok and Error)",
    exact_outcome_delivery:
      "unsat (PROVED for all outcome x ok_throws x err_throws: resolve => (1,0), reject => (0,1))",
    non_throwing_exact_once:
      "unsat (PROVED when onDone does not throw: resolve => (1,0), reject => (0,1))",
    no_unhandled_rejection_on_ok_throw:
      "unsat (PROVED when promise resolves and onDone(Ok(v)) throws: .catch settles cleanly without unhandled rejection)",
  };

  const expectedChecks = [
    "single_shot_at_most_once",
    "mutually_exclusive_ok_error",
    "exact_outcome_delivery",
    "non_throwing_exact_once",
    "no_unhandled_rejection_on_ok_throw",
  ];

  for (const name of expectedChecks) {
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
// 3. Real-code runtime checks on compiled Relude_Js_Promise.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks (Relude_Js_Promise.res.mjs) ===");

async function runRealChecks() {
  // 3.1 toIO non-throwing resolve & reject
  {
    const okCalls = [];
    IO.unsafeRunAsync((res) => okCalls.push(res), RPromise.toIO(Promise.resolve(42)));

    const errCalls = [];
    IO.unsafeRunAsync((res) => errCalls.push(res), RPromise.toIO(Promise.reject("boom")));

    await flushMicrotasks();

    const passed =
      okCalls.length === 1 &&
      okCalls[0].TAG === "Ok" &&
      okCalls[0]._0 === 42 &&
      errCalls.length === 1 &&
      errCalls[0].TAG === "Error";

    record(
      "real",
      "real_toIO_non_throwing_resolve_and_reject",
      passed,
      passed
        ? "resolve => 1 Ok(42) call, reject => 1 Error call"
        : `okCalls=${JSON.stringify(okCalls)}, errCalls=${JSON.stringify(errCalls)}`
    );
  }

  // 3.2 toIOLazy non-throwing resolve, reject, and laziness
  {
    let invoked = 0;
    const lazyOk = RPromise.toIOLazy(() => {
      invoked++;
      return Promise.resolve(99);
    });
    const lazyBeforeRun = invoked === 0;

    const okCalls = [];
    IO.unsafeRunAsync((res) => okCalls.push(res), lazyOk);

    const errCalls = [];
    IO.unsafeRunAsync(
      (res) => errCalls.push(res),
      RPromise.toIOLazy(() => Promise.reject("lazy-boom"))
    );

    await flushMicrotasks();

    const passed =
      lazyBeforeRun &&
      invoked === 1 &&
      okCalls.length === 1 &&
      okCalls[0].TAG === "Ok" &&
      okCalls[0]._0 === 99 &&
      errCalls.length === 1 &&
      errCalls[0].TAG === "Error";

    record(
      "real",
      "real_toIOLazy_non_throwing_and_laziness",
      passed,
      passed
        ? "thunk stayed lazy until unsafeRunAsync; resolve => 1 Ok(99) call, reject => 1 Error call"
        : `lazyBeforeRun=${lazyBeforeRun}, invoked=${invoked}, okCalls=${JSON.stringify(okCalls)}, errCalls=${JSON.stringify(errCalls)}`
    );
  }

  // 3.3 toIO throwing onDone(Ok(v)) must still be single-shot (never invoke onDone(Error(...)))
  {
    const calls = [];
    const unhandled = [];
    const onUnhandled = (reason) => unhandled.push(reason);
    process.on("unhandledRejection", onUnhandled);
    try {
      IO.unsafeRunAsync(
        (res) => {
          calls.push(res.TAG);
          if (res.TAG === "Ok") {
            throw new Error("downstream-callback-throw");
          }
        },
        RPromise.toIO(Promise.resolve(42))
      );
      await flushMicrotasks();
    } finally {
      process.off("unhandledRejection", onUnhandled);
    }

    const passed = calls.length === 1 && calls[0] === "Ok" && unhandled.length === 0;
    record(
      "real",
      "real_toIO_throwing_onDone_single_shot",
      passed,
      passed
        ? "onDone called once with Ok and 0 unhandled rejections when onDone(Ok(v)) throws"
        : `calls=[${calls.join(", ")}] (count=${calls.length}, expected 1 [Ok]), unhandledRejections=${unhandled.length}`
    );
  }

  // 3.4 toIOLazy throwing onDone(Ok(v)) must still be single-shot (never invoke onDone(Error(...)))
  {
    const calls = [];
    const unhandled = [];
    const onUnhandled = (reason) => unhandled.push(reason);
    process.on("unhandledRejection", onUnhandled);
    try {
      IO.unsafeRunAsync(
        (res) => {
          calls.push(res.TAG);
          if (res.TAG === "Ok") {
            throw new Error("downstream-lazy-throw");
          }
        },
        RPromise.toIOLazy(() => Promise.resolve(42))
      );
      await flushMicrotasks();
    } finally {
      process.off("unhandledRejection", onUnhandled);
    }

    const passed = calls.length === 1 && calls[0] === "Ok" && unhandled.length === 0;
    record(
      "real",
      "real_toIOLazy_throwing_onDone_single_shot",
      passed,
      passed
        ? "onDone called once with Ok and 0 unhandled rejections when onDone(Ok(v)) throws"
        : `calls=[${calls.join(", ")}] (count=${calls.length}, expected 1 [Ok]), unhandledRejections=${unhandled.length}`
    );
  }

  // 3.5 Exhaustive 2 (toIO/toIOLazy) x 2 (resolve/reject) x 2 (onDone throws/normal) matrix
  {
    const issues = [];
    const unhandled = [];
    const onUnhandled = (reason) => unhandled.push(reason);
    process.on("unhandledRejection", onUnhandled);
    try {
      const variants = [
        { name: "toIO", make: (pFactory) => RPromise.toIO(pFactory()) },
        { name: "toIOLazy", make: (pFactory) => RPromise.toIOLazy(pFactory) },
      ];
      for (const variant of variants) {
        for (const outcome of ["resolve", "reject"]) {
          for (const shouldThrow of [false, true]) {
            const calls = [];
            const pFactory = () =>
              outcome === "resolve" ? Promise.resolve(7) : Promise.reject("err");
            IO.unsafeRunAsync((res) => {
              calls.push(res.TAG);
              if (shouldThrow) {
                throw new Error(`throw-${variant.name}-${outcome}`);
              }
            }, variant.make(pFactory));
            await flushMicrotasks();

            const expectedTag = outcome === "resolve" ? "Ok" : "Error";
            if (calls.length !== 1 || calls[0] !== expectedTag) {
              issues.push(
                `${variant.name}(${outcome}, throw=${shouldThrow}): calls=[${calls.join(", ")}] (expected [${expectedTag}])`
              );
            }
          }
        }
      }
    } finally {
      process.off("unhandledRejection", onUnhandled);
    }

    record(
      "real",
      "real_exhaustive_matrix_8",
      issues.length === 0,
      issues.length === 0
        ? "all 8/8 combinations (toIO/toIOLazy x resolve/reject x throwing/non-throwing onDone) invoked onDone exactly once with exact tag"
        : issues.join("; ")
    );
  }
}

await runRealChecks();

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
