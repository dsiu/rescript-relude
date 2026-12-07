#!/usr/bin/env node
/**
 * Formal verification suite for Relude_IO parallel join & AST-rewriting error combinators.
 *
 * Sync commit: b08accb (fix(io): guard parallel joins against duplicate callbacks and fix Apply error precedence)
 * Covers: src/Relude_IO.res (compiled to src/Relude_IO.res.mjs)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled Relude_IO.res.mjs).
 * Exit code: 0 if all checks pass, 1 if any check fails (including known baseline findings).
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
const resPath = path.join(repoRoot, "src/Relude_IO.res");
const mjsPath = path.join(repoRoot, "src/Relude_IO.res.mjs");
const smtPath = path.join(__dirname, "io_parallel.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function ok(v) {
  return { TAG: "Ok", _0: v };
}

function err(e) {
  return { TAG: "Error", _0: e };
}

function formatResult(r) {
  if (!r || typeof r !== "object") return String(r);
  if (r.TAG === "Ok") return `Ok(${formatResult(r._0)})`;
  if (r.TAG === "Error") return `Error(${formatResult(r._0)})`;
  return JSON.stringify(r);
}

function deepEqual(a, b) {
  if (Object.is(a, b)) return true;
  if (typeof a !== "object" || typeof b !== "object" || a === null || b === null) {
    return false;
  }
  const keysA = Object.keys(a);
  const keysB = Object.keys(b);
  if (keysA.length !== keysB.length) return false;
  for (const k of keysA) {
    if (!Object.prototype.hasOwnProperty.call(b, k)) return false;
    if (!deepEqual(a[k], b[k])) return false;
  }
  return true;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(resPath, "utf8");
  const mjsSrc = fs.readFileSync(mjsPath, "utf8");

  function extractResFn(name) {
    const re = new RegExp(`(?:let rec|and|let)\\s+${name}\\b[\\s\\S]*?(?=\\n(?:@ocaml\\.doc|let |and |module )|$)`);
    const m = resSrc.match(re);
    return m ? m[0] : null;
  }

  function extractMjsFn(name) {
    const re = new RegExp(`function ${name}\\([^)]*\\) \\{[\\s\\S]*?\\n\\}`);
    const m = mjsSrc.match(re);
    return m ? m[0] : null;
  }

  const requiredExports = [
    "unsafeRunAsyncPar2",
    "unsafeRunAsyncPar3",
    "catchErrorApply",
    "flipApply",
    "summonErrorApply",
    "unsummonErrorApply",
  ];
  const missingExports = requiredExports.filter((fn) => typeof IO[fn] !== "function");

  const par2Body = extractResFn("unsafeRunAsyncPar2");
  const par3Body = extractResFn("unsafeRunAsyncPar3");
  const catchApplyBody = extractResFn("catchErrorApply");
  const flipApplyBody = extractResFn("flipApply");
  const summonApplyBody = extractResFn("summonErrorApply");
  const unsummonApplyBody = extractResFn("unsummonErrorApply");

  const par2Mjs = extractMjsFn("unsafeRunAsyncPar2");
  const par3Mjs = extractMjsFn("unsafeRunAsyncPar3");
  const catchApplyMjs = extractMjsFn("catchErrorApply");
  const flipApplyMjs = extractMjsFn("flipApply");
  const summonApplyMjs = extractMjsFn("summonErrorApply");

  const syncIssues = [];
  if (missingExports.length > 0) {
    syncIssues.push(`missing JS exports in Relude_IO.res.mjs: ${missingExports.join(", ")}`);
  }
  if (
    !par2Body ||
    !par2Body.includes("let refA = ref(None)") ||
    !par2Body.includes("let refB = ref(None)") ||
    !par2Body.includes("let isDone = ref(false)") ||
    !par2Body.includes("if !isDone.contents") ||
    !par2Body.includes("isDone := true") ||
    !par2Body.includes("switch refB.contents") ||
    !par2Body.includes("switch refA.contents")
  ) {
    syncIssues.push("unsafeRunAsyncPar2 (.res) no longer matches modeled refA/refB/isDone structure");
  }
  if (
    !par3Body ||
    !par3Body.includes("let refA = ref(None)") ||
    !par3Body.includes("let refB = ref(None)") ||
    !par3Body.includes("let refC = ref(None)") ||
    !par3Body.includes("let isDone = ref(false)") ||
    !par3Body.includes("if !isDone.contents") ||
    !par3Body.includes("isDone := true") ||
    !par3Body.includes("switch (refB.contents, refC.contents)")
  ) {
    syncIssues.push("unsafeRunAsyncPar3 (.res) no longer matches modeled refA/refB/refC/isDone structure");
  }
  if (!catchApplyBody || !catchApplyBody.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("catchErrorApply (.res) no longer delegates to unsafeRunAsyncPar2");
  }
  if (!flipApplyBody || !flipApplyBody.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("flipApply (.res) no longer delegates to unsafeRunAsyncPar2");
  }
  if (!summonApplyBody || !summonApplyBody.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("summonErrorApply (.res) no longer delegates to unsafeRunAsyncPar2");
  }
  if (!unsummonApplyBody || !unsummonApplyBody.includes("flatMap") || !unsummonApplyBody.includes("unsummonError")) {
    syncIssues.push("unsummonErrorApply (.res) no longer matches expected `flatMap` + `unsummonError` structure");
  }
  if (!par2Mjs || !par2Mjs.includes("isDone.contents") || !par2Mjs.includes("isDone.contents = true")) {
    syncIssues.push("compiled unsafeRunAsyncPar2 (.res.mjs) missing isDone guard");
  }
  if (!par3Mjs || !par3Mjs.includes("isDone.contents") || !par3Mjs.includes("isDone.contents = true")) {
    syncIssues.push("compiled unsafeRunAsyncPar3 (.res.mjs) missing isDone guard");
  }
  if (!catchApplyMjs || !catchApplyMjs.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("compiled catchErrorApply (.res.mjs) missing unsafeRunAsyncPar2 delegation");
  }
  if (!flipApplyMjs || !flipApplyMjs.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("compiled flipApply (.res.mjs) missing unsafeRunAsyncPar2 delegation");
  }
  if (!summonApplyMjs || !summonApplyMjs.includes("unsafeRunAsyncPar2")) {
    syncIssues.push("compiled summonErrorApply (.res.mjs) missing unsafeRunAsyncPar2 delegation");
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_IO.res and src/Relude_IO.res.mjs match modeled functions & structures"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Parallel Join Model Checks ===");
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
    par2_multi_shot_at_most_once:
      "sat — counterexample: A(v1) sets refA=Some(v1); B(v2) sees refA=Some(v1) and calls onDone(v1, v2) without setting a done guard or clearing refA; B(v3) sees refA=Some(v1) again and calls onDone(v1, v3) (doneCount = 2 > 1)",
    par3_multi_shot_at_most_once:
      "sat — counterexample: A(v1) sets refA=Some(v1); B(v2) sets refB=Some(v2); C(v3) sees (refA, refB) both Some and calls onDone(v1, v2, v3) without a done guard; C(v4) sees (refA, refB) still Some and calls onDone(v1, v2, v4) (doneCount = 2 > 1)",
  };

  const expectedChecks = [
    "par2_single_shot_exactly_once",
    "par2_multi_shot_at_most_once",
    "par3_single_shot_exactly_once",
    "par3_multi_shot_at_most_once",
  ];

  for (const name of expectedChecks) {
    const verdict = parsed.get(name);
    if (verdict === "unsat") {
      record("z3", `z3:${name}`, true, "unsat (PROVED for all modeled traces & values)");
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
// 3. Real-code exhaustive permutation & interleaving check on Relude_IO.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Exhaustive Parallel Join Checks (Relude_IO.res.mjs) ===");
{
  function makeBranchIO(isAsync, result, pendingSlots, slotIndex) {
    if (!isAsync) {
      return result.TAG === "Ok" ? IO.pure(result._0) : IO.$$throw(result._0);
    }
    return IO.async((cb) => {
      pendingSlots[slotIndex] = () => cb(result);
    });
  }

  // Par2: 2 completion orders x 2^2 sync/async x 2^2 Ok/Error = 32 combinations
  {
    const orders2 = [
      [0, 1],
      [1, 0],
    ];
    let tested = 0;
    let failure = null;

    for (const order of orders2) {
      for (const asyncA of [false, true]) {
        for (const asyncB of [false, true]) {
          for (const okA of [true, false]) {
            for (const okB of [true, false]) {
              tested++;
              const resA = okA ? ok("A") : err("eA");
              const resB = okB ? ok("B") : err("eB");
              const slots = [null, null];
              const ioA = makeBranchIO(asyncA, resA, slots, 0);
              const ioB = makeBranchIO(asyncB, resB, slots, 1);

              const calls = [];
              IO.unsafeRunAsyncPar2((a, b) => calls.push([a, b]), ioA, ioB);
              for (const idx of order) {
                if (slots[idx]) slots[idx]();
              }

              if (
                calls.length !== 1 ||
                !deepEqual(calls[0][0], resA) ||
                !deepEqual(calls[0][1], resB)
              ) {
                failure = `order=${JSON.stringify(order)} async=[${asyncA},${asyncB}] ok=[${okA},${okB}] calls=${calls.length}`;
                break;
              }
            }
            if (failure) break;
          }
          if (failure) break;
        }
        if (failure) break;
      }
      if (failure) break;
    }

    record(
      "real-par",
      "real_par2_exhaustive_32",
      failure === null && tested === 32,
      failure === null
        ? `all ${tested}/32 order x sync/async x Ok/Error combinations invoked onDone exactly once with exact results`
        : failure
    );
  }

  // Par3: 6 completion orders x 2^3 sync/async x 2^3 Ok/Error = 384 combinations
  {
    const orders3 = [
      [0, 1, 2],
      [0, 2, 1],
      [1, 0, 2],
      [1, 2, 0],
      [2, 0, 1],
      [2, 1, 0],
    ];
    let tested = 0;
    let failure = null;

    for (const order of orders3) {
      for (const asyncA of [false, true]) {
        for (const asyncB of [false, true]) {
          for (const asyncC of [false, true]) {
            for (const okA of [true, false]) {
              for (const okB of [true, false]) {
                for (const okC of [true, false]) {
                  tested++;
                  const resA = okA ? ok("A") : err("eA");
                  const resB = okB ? ok("B") : err("eB");
                  const resC = okC ? ok("C") : err("eC");
                  const slots = [null, null, null];
                  const ioA = makeBranchIO(asyncA, resA, slots, 0);
                  const ioB = makeBranchIO(asyncB, resB, slots, 1);
                  const ioC = makeBranchIO(asyncC, resC, slots, 2);

                  const calls = [];
                  IO.unsafeRunAsyncPar3((a, b, c) => calls.push([a, b, c]), ioA, ioB, ioC);
                  for (const idx of order) {
                    if (slots[idx]) slots[idx]();
                  }

                  if (
                    calls.length !== 1 ||
                    !deepEqual(calls[0][0], resA) ||
                    !deepEqual(calls[0][1], resB) ||
                    !deepEqual(calls[0][2], resC)
                  ) {
                    failure = `order=${JSON.stringify(order)} async=[${asyncA},${asyncB},${asyncC}] ok=[${okA},${okB},${okC}] calls=${calls.length}`;
                    break;
                  }
                }
                if (failure) break;
              }
              if (failure) break;
            }
            if (failure) break;
          }
          if (failure) break;
        }
        if (failure) break;
      }
      if (failure) break;
    }

    record(
      "real-par",
      "real_par3_exhaustive_384",
      failure === null && tested === 384,
      failure === null
        ? `all ${tested}/384 order x sync/async x Ok/Error combinations invoked onDone exactly once with exact results`
        : failure
    );
  }

  // Replay Z3 multi-shot counterexample on real unsafeRunAsyncPar2
  {
    let cbA = null;
    let cbB = null;
    const ioA = IO.async((cb) => {
      cbA = cb;
    });
    const ioB = IO.async((cb) => {
      cbB = cb;
    });
    const calls = [];
    IO.unsafeRunAsyncPar2((a, b) => calls.push([a, b]), ioA, ioB);
    cbA(ok(1));
    cbB(ok(2));
    cbB(ok(3));

    record(
      "real-par",
      "real_par2_multi_shot_at_most_once",
      calls.length <= 1,
      calls.length <= 1
        ? `doneCount = ${calls.length}`
        : `doneCount = ${calls.length} (> 1); trace A(Ok(1)) -> B(Ok(2)) -> B(Ok(3)) fired onDone twice: (${formatResult(calls[0][0])}, ${formatResult(calls[0][1])}) and (${formatResult(calls[1][0])}, ${formatResult(calls[1][1])})`
    );
  }

  // Replay Z3 multi-shot counterexample on real unsafeRunAsyncPar3
  {
    let cbA = null;
    let cbB = null;
    let cbC = null;
    const ioA = IO.async((cb) => {
      cbA = cb;
    });
    const ioB = IO.async((cb) => {
      cbB = cb;
    });
    const ioC = IO.async((cb) => {
      cbC = cb;
    });
    const calls = [];
    IO.unsafeRunAsyncPar3((a, b, c) => calls.push([a, b, c]), ioA, ioB, ioC);
    cbA(ok(1));
    cbB(ok(2));
    cbC(ok(3));
    cbC(ok(4));

    record(
      "real-par",
      "real_par3_multi_shot_at_most_once",
      calls.length <= 1,
      calls.length <= 1
        ? `doneCount = ${calls.length}`
        : `doneCount = ${calls.length} (> 1); trace A(Ok(1)) -> B(Ok(2)) -> C(Ok(3)) -> C(Ok(4)) fired onDone twice: (${formatResult(calls[0][0])}, ${formatResult(calls[0][1])}, ${formatResult(calls[0][2])}) and (${formatResult(calls[1][0])}, ${formatResult(calls[1][1])}, ${formatResult(calls[1][2])})`
    );
  }
}

// ============================================================================
// 4. Real-code bounded AST semantic equivalence checks (depth <= 2)
// ============================================================================
console.log("\n=== 4. Real-Code Bounded AST Semantic Equivalence Checks (depth <= 2) ===");
{
  // Deterministic synchronous/deferred driver for IO.unsafeRunAsync
  function runIO(buildIO) {
    const queue = [];
    const deferAsync = (res) =>
      IO.async((cb) => {
        queue.push(() => cb(res));
      });
    const io = buildIO(deferAsync);
    const done = [];
    IO.unsafeRunAsync((res) => done.push(res), io);
    let steps = 0;
    while (queue.length > 0) {
      if (++steps > 1000) {
        throw new Error("Deferred queue exceeded 1000 steps");
      }
      queue.shift()();
    }
    if (done.length !== 1) {
      throw new Error(`Expected exactly 1 completion, got ${done.length}`);
    }
    return done[0];
  }

  // Build bounded AST descriptors up to depth 2 for IO.t<int, string>
  function buildErrorChannelASTs() {
    const depth0 = [
      { desc: "Pure(1)", depth: 0, hasApply: false, build: () => IO.pure(1) },
      { desc: 'Throw("e1")', depth: 0, hasApply: false, build: () => IO.$$throw("e1") },
      { desc: 'Throw("e2")', depth: 0, hasApply: false, build: () => IO.$$throw("e2") },
      { desc: "Suspend(() => 2)", depth: 0, hasApply: false, build: () => IO.suspend(() => 2) },
      {
        desc: "SuspendIO(() => Pure(3))",
        depth: 0,
        hasApply: false,
        build: () => IO.suspendIO(() => IO.pure(3)),
      },
      {
        desc: 'SuspendIO(() => Throw("e3"))',
        depth: 0,
        hasApply: false,
        build: () => IO.suspendIO(() => IO.$$throw("e3")),
      },
      {
        desc: "Async(Ok(4))",
        depth: 0,
        hasApply: false,
        build: (deferAsync) => deferAsync(ok(4)),
      },
      {
        desc: 'Async(Error("e4"))',
        depth: 0,
        hasApply: false,
        build: (deferAsync) => deferAsync(err("e4")),
      },
    ];

    const fnLeaves = [
      { desc: "Pure(x => x + 10)", build: () => IO.pure((x) => x + 10) },
      { desc: 'Throw("eLeft")', build: () => IO.$$throw("eLeft") },
      { desc: "Suspend(() => x => x + 20)", build: () => IO.suspend(() => (x) => x + 20) },
      {
        desc: 'SuspendIO(() => Throw("ef1"))',
        build: () => IO.suspendIO(() => IO.$$throw("ef1")),
      },
      {
        desc: "Async(Ok(x => x + 30))",
        build: (deferAsync) => deferAsync(ok((x) => x + 30)),
      },
      {
        desc: 'Async(Error("ef2"))',
        build: (deferAsync) => deferAsync(err("ef2")),
      },
    ];

    const depth1NoApply = [];
    for (const c of depth0) {
      depth1NoApply.push({
        desc: `Map(x => x * 2, ${c.desc})`,
        depth: 1,
        hasApply: false,
        build: (d) => IO.map((x) => x * 2, c.build(d)),
      });
      depth1NoApply.push({
        desc: `FlatMap(x => Pure(x + 1), ${c.desc})`,
        depth: 1,
        hasApply: false,
        build: (d) => IO.flatMap((x) => IO.pure(x + 1), c.build(d)),
      });
      depth1NoApply.push({
        desc: `FlatMap(_ => Throw("efm"), ${c.desc})`,
        depth: 1,
        hasApply: false,
        build: (d) => IO.flatMap(() => IO.$$throw("efm"), c.build(d)),
      });
      depth1NoApply.push({
        desc: `SuspendIO(() => ${c.desc})`,
        depth: 1,
        hasApply: false,
        build: (d) => IO.suspendIO(() => c.build(d)),
      });
    }

    const depth1Apply = [];
    // Put Throw x Throw early so minimal counterexample is found first
    for (const f of fnLeaves) {
      for (const a of depth0) {
        depth1Apply.push({
          desc: `Apply(${f.desc}, ${a.desc})`,
          depth: 1,
          hasApply: true,
          build: (d) => IO.apply(f.build(d), a.build(d)),
        });
      }
    }

    // Representative depth-2 ASTs (non-Apply and with-Apply)
    const repNoApply = [
      depth1NoApply[0], // Map(Pure)
      depth1NoApply[4], // Map(Throw)
      depth1NoApply[1], // FlatMap(Pure, Pure)
      depth1NoApply[6], // FlatMap(Throw, Throw)
      depth1NoApply[24], // Map(Async Ok)
      depth1NoApply[28], // Map(Async Error)
      depth1NoApply[16], // Map(SuspendIO Pure)
      depth1NoApply[20], // Map(SuspendIO Throw)
    ];

    const depth2NoApply = [];
    for (const c of repNoApply) {
      depth2NoApply.push({
        desc: `Map(x => x + 5, ${c.desc})`,
        depth: 2,
        hasApply: false,
        build: (d) => IO.map((x) => x + 5, c.build(d)),
      });
      depth2NoApply.push({
        desc: `FlatMap(x => Pure(x * 3), ${c.desc})`,
        depth: 2,
        hasApply: false,
        build: (d) => IO.flatMap((x) => IO.pure(x * 3), c.build(d)),
      });
      depth2NoApply.push({
        desc: `FlatMap(_ => Throw("efm2"), ${c.desc})`,
        depth: 2,
        hasApply: false,
        build: (d) => IO.flatMap(() => IO.$$throw("efm2"), c.build(d)),
      });
    }

    // Include representative Apply nodes covering every fnLeaf constructor (Pure, Throw, Suspend, SuspendIO, Async)
    const repApply = depth1Apply.filter(
      (c) => c.desc.endsWith(", Pure(1))") || c.desc.endsWith(', Throw("e1"))')
    );
    const depth2Apply = [];
    for (const c of repApply) {
      depth2Apply.push({
        desc: `Map(x => x + 5, ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.map((x) => x + 5, c.build(d)),
      });
      depth2Apply.push({
        desc: `FlatMap(x => Pure(x + 1), ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.flatMap((x) => IO.pure(x + 1), c.build(d)),
      });
      depth2Apply.push({
        desc: `Apply(Pure(x => x + 1), ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.apply(IO.pure((x) => x + 1), c.build(d)),
      });
      depth2Apply.push({
        desc: `Apply(Throw("eLeft"), ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.apply(IO.$$throw("eLeft"), c.build(d)),
      });
    }
    for (const c of repNoApply) {
      depth2Apply.push({
        desc: `Apply(Throw("eLeft"), ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.apply(IO.$$throw("eLeft"), c.build(d)),
      });
      depth2Apply.push({
        desc: `Apply(Pure(x => x + 1), ${c.desc})`,
        depth: 2,
        hasApply: true,
        build: (d) => IO.apply(IO.pure((x) => x + 1), c.build(d)),
      });
    }

    const nonApply = [...depth0, ...depth1NoApply, ...depth2NoApply];
    // Sort full list by (depth, desc.length) so reported counterexample is minimal
    const full = [...nonApply, ...depth1Apply, ...depth2Apply].sort(
      (a, b) => a.depth - b.depth || a.desc.length - b.desc.length
    );
    return { nonApply, full };
  }

  const { nonApply, full } = buildErrorChannelASTs();

  function checkEquivalence(name, asts, transform, expectedFromBase) {
    let firstFail = null;
    for (const ast of asts) {
      const baseRes = runIO(ast.build);
      const expected = expectedFromBase(baseRes);
      const actual = runIO((d) => transform(ast.build(d)));
      if (!deepEqual(actual, expected)) {
        firstFail = { desc: ast.desc, baseRes, expected, actual };
        break;
      }
    }
    if (!firstFail) {
      record("ast", name, true, `all ${asts.length} ASTs (depth <= 2) matched reference spec`);
    } else {
      record(
        "ast",
        name,
        false,
        `counterexample ${firstFail.desc}: unsafeRunAsync=${formatResult(firstFail.baseRes)}, expected=${formatResult(firstFail.expected)}, actual=${formatResult(firstFail.actual)}`
      );
    }
  }

  // 4a. catchError
  const catchHandler = (e) => IO.pure(`caught:${e}`);
  const catchSpec = (baseRes) =>
    baseRes.TAG === "Ok" ? baseRes : ok(`caught:${baseRes._0}`);

  checkEquivalence(
    "ast_catchError_non_apply",
    nonApply,
    (io) => IO.catchError(catchHandler, io),
    catchSpec
  );
  checkEquivalence(
    "ast_catchError_full_with_apply",
    full,
    (io) => IO.catchError(catchHandler, io),
    catchSpec
  );

  // 4b. flip
  const flipSpec = (baseRes) =>
    baseRes.TAG === "Ok" ? err(baseRes._0) : ok(baseRes._0);

  checkEquivalence("ast_flip_non_apply", nonApply, (io) => IO.flip(io), flipSpec);
  checkEquivalence("ast_flip_full_with_apply", full, (io) => IO.flip(io), flipSpec);

  // 4c. summonError
  const summonSpec = (baseRes) => ok(baseRes);

  checkEquivalence(
    "ast_summonError_non_apply",
    nonApply,
    (io) => IO.summonError(io),
    summonSpec
  );
  checkEquivalence(
    "ast_summonError_full_with_apply",
    full,
    (io) => IO.summonError(io),
    summonSpec
  );

  // 4d. unsummonError (for IO.t<result<int, string>, Void.t> — outer error channel uninhabited)
  {
    const voidLeaves = [
      { desc: "Pure(Ok(1))", depth: 0, build: () => IO.pure(ok(1)) },
      { desc: 'Pure(Error("e1"))', depth: 0, build: () => IO.pure(err("e1")) },
      { desc: "Suspend(() => Ok(2))", depth: 0, build: () => IO.suspend(() => ok(2)) },
      { desc: 'Suspend(() => Error("e2"))', depth: 0, build: () => IO.suspend(() => err("e2")) },
      {
        desc: "SuspendIO(() => Pure(Ok(3)))",
        depth: 0,
        build: () => IO.suspendIO(() => IO.pure(ok(3))),
      },
      {
        desc: 'SuspendIO(() => Pure(Error("e3")))',
        depth: 0,
        build: () => IO.suspendIO(() => IO.pure(err("e3"))),
      },
      {
        desc: "Async(Ok(Ok(4)))",
        depth: 0,
        build: (d) => d(ok(ok(4))),
      },
      {
        desc: 'Async(Ok(Error("e4")))',
        depth: 0,
        build: (d) => d(ok(err("e4"))),
      },
    ];

    const voidIntLeaves = [
      { desc: "Pure(1)", build: () => IO.pure(1) },
      { desc: "Suspend(() => 2)", build: () => IO.suspend(() => 2) },
      { desc: "SuspendIO(() => Pure(3))", build: () => IO.suspendIO(() => IO.pure(3)) },
      { desc: "Async(Ok(4))", build: (d) => d(ok(4)) },
    ];

    const voidFnLeaves = [
      { desc: "Pure(x => Ok(x + 10))", build: () => IO.pure((x) => ok(x + 10)) },
      { desc: 'Pure(_ => Error("ef1"))', build: () => IO.pure(() => err("ef1")) },
      { desc: "Suspend(() => x => Ok(x + 20))", build: () => IO.suspend(() => (x) => ok(x + 20)) },
      {
        desc: "Async(Ok(x => Ok(x + 30)))",
        build: (d) => d(ok((x) => ok(x + 30))),
      },
      {
        desc: 'Async(Ok(_ => Error("ef2")))',
        build: (d) => d(ok(() => err("ef2"))),
      },
    ];

    const unsummonDepth1 = [];
    for (const c of voidIntLeaves) {
      unsummonDepth1.push({
        desc: `Map(x => Ok(x * 2), ${c.desc})`,
        depth: 1,
        build: (d) => IO.map((x) => ok(x * 2), c.build(d)),
      });
      unsummonDepth1.push({
        desc: `Map(_ => Error("em"), ${c.desc})`,
        depth: 1,
        build: (d) => IO.map(() => err("em"), c.build(d)),
      });
      unsummonDepth1.push({
        desc: `FlatMap(x => Pure(Ok(x + 1)), ${c.desc})`,
        depth: 1,
        build: (d) => IO.flatMap((x) => IO.pure(ok(x + 1)), c.build(d)),
      });
      unsummonDepth1.push({
        desc: `FlatMap(_ => Pure(Error("efm")), ${c.desc})`,
        depth: 1,
        build: (d) => IO.flatMap(() => IO.pure(err("efm")), c.build(d)),
      });
    }
    for (const f of voidFnLeaves) {
      for (const a of voidIntLeaves) {
        unsummonDepth1.push({
          desc: `Apply(${f.desc}, ${a.desc})`,
          depth: 1,
          build: (d) => IO.apply(f.build(d), a.build(d)),
        });
      }
    }

    const unsummonDepth2 = [];
    for (const c of unsummonDepth1.slice(0, 12)) {
      unsummonDepth2.push({
        desc: `SuspendIO(() => ${c.desc})`,
        depth: 2,
        build: (d) => IO.suspendIO(() => c.build(d)),
      });
      unsummonDepth2.push({
        desc: `Map(r => r, ${c.desc})`,
        depth: 2,
        build: (d) => IO.map((r) => r, c.build(d)),
      });
      unsummonDepth2.push({
        desc: `FlatMap(r => Pure(r), ${c.desc})`,
        depth: 2,
        build: (d) => IO.flatMap((r) => IO.pure(r), c.build(d)),
      });
      unsummonDepth2.push({
        desc: `Apply(Pure(r => r), ${c.desc})`,
        depth: 2,
        build: (d) => IO.apply(IO.pure((r) => r), c.build(d)),
      });
    }

    const unsummonAll = [...voidLeaves, ...unsummonDepth1, ...unsummonDepth2];
    const unwrapOk = (baseRes) => {
      if (baseRes.TAG !== "Ok") {
        throw new Error(`Expected Ok(result) for Void error channel, got ${formatResult(baseRes)}`);
      }
      return baseRes._0;
    };

    checkEquivalence(
      "ast_unsummonError_full_with_apply",
      unsummonAll,
      (io) => IO.unsummonError(io),
      unwrapOk
    );
  }
}

// ============================================================================
// 5. Summary & Exit Code
// ============================================================================
const elapsedMs = Math.round(performance.now() - startMs);
const passedCount = results.filter((r) => r.passed).length;
const failedCount = results.length - passedCount;

console.log("\n=== Summary ===");
console.log(
  `Total: ${results.length} | Passed: ${passedCount} | Failed: ${failedCount} | Elapsed: ${elapsedMs}ms`
);

if (failedCount > 0) {
  console.log("\nFailed checks:");
  for (const r of results.filter((x) => !x.passed)) {
    console.log(`  - ${r.name}: ${r.detail}`);
  }
  process.exit(1);
}
process.exit(0);
