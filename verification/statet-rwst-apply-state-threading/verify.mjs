#!/usr/bin/env node
/**
 * Formal verification suite for Relude_StateT.apply and Relude_RWST.applyWithAppendLog
 * sequential state threading, Applicative laws, and Monad-Apply coherence.
 *
 * Sync commit: 717f362 (fix(statet,rwst): thread state sequentially in StateT.apply and RWST.applyWithAppendLog)
 * Covers:
 *   - src/Relude_StateT.res:78-86 (compiled to src/Relude_StateT.res.mjs:80-93)
 *   - src/Relude_RWST.res:69-78 (compiled to src/Relude_RWST.res.mjs:58-75)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as StateT from "../../src/Relude_StateT.res.mjs";
import * as RWST from "../../src/Relude_RWST.res.mjs";
import * as Identity from "../../src/Relude_Identity.res.mjs";
import * as Option from "../../src/Relude_Option.res.mjs";
import * as WriterT from "../../src/Relude_WriterT.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const stateTResPath = path.join(repoRoot, "src/Relude_StateT.res");
const stateTMjsPath = path.join(repoRoot, "src/Relude_StateT.res.mjs");
const rwstResPath = path.join(repoRoot, "src/Relude_RWST.res");
const rwstMjsPath = path.join(repoRoot, "src/Relude_RWST.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function deepEqual(a, b) {
  return JSON.stringify(a) === JSON.stringify(b);
}

function listToArray(lst) {
  const out = [];
  let cur = lst;
  while (cur !== 0 && cur !== undefined) {
    out.push(cur.hd);
    cur = cur.tl;
  }
  return out;
}

function extractBlock(src, startRegex, endRegex) {
  const startMatch = startRegex.exec(src);
  if (!startMatch) return null;
  const rest = src.slice(startMatch.index);
  const endMatch = endRegex.exec(rest.slice(1));
  return endMatch ? rest.slice(0, endMatch.index + 1) : rest;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const stateTRes = fs.readFileSync(stateTResPath, "utf8");
  const stateTMjs = fs.readFileSync(stateTMjsPath, "utf8");
  const rwstRes = fs.readFileSync(rwstResPath, "utf8");
  const rwstMjs = fs.readFileSync(rwstMjsPath, "utf8");
  const syncIssues = [];

  if (typeof StateT.WithMonad !== "function") {
    syncIssues.push("Relude_StateT.WithMonad export is missing or not a function");
  }
  if (!StateT.State || typeof StateT.State.apply !== "function") {
    syncIssues.push("Relude_StateT.State.apply export is missing or not a function");
  }
  if (typeof RWST.WithMonad !== "function") {
    syncIssues.push("Relude_RWST.WithMonad export is missing or not a function");
  }

  const stateTApplyRes = extractBlock(
    stateTRes,
    /\n  let apply:/,
    /\n  let bind:/
  );
  if (!stateTApplyRes) {
    syncIssues.push("let apply not found in src/Relude_StateT.res");
  } else {
    if (!/M\.flat_map/.test(stateTApplyRes)) {
      syncIssues.push("Relude_StateT.apply (.res) does not sequence via M.flat_map");
    }
    if (/M\.apply/.test(stateTApplyRes)) {
      syncIssues.push("Relude_StateT.apply (.res) still calls M.apply instead of threading state via M.flat_map");
    }
    if (/_s1/.test(stateTApplyRes)) {
      syncIssues.push("Relude_StateT.apply (.res) still discards _s1");
    }
  }

  const stateTApplyMjs = extractBlock(
    stateTMjs,
    /\n  let apply = /,
    /\n  let bind = /
  );
  if (!stateTApplyMjs) {
    syncIssues.push("let apply not found in src/Relude_StateT.res.mjs");
  } else {
    if (!/M\.flat_map/.test(stateTApplyMjs)) {
      syncIssues.push("Relude_StateT.apply (.res.mjs) does not use M.flat_map");
    }
    if (/M\.apply/.test(stateTApplyMjs)) {
      syncIssues.push("Relude_StateT.apply (.res.mjs) still calls M.apply");
    }
  }

  const rwstApplyRes = extractBlock(
    rwstRes,
    /\n  let applyWithAppendLog:/,
    /\n  let pureWithEmptyLog:/
  );
  if (!rwstApplyRes) {
    syncIssues.push("let applyWithAppendLog not found in src/Relude_RWST.res");
  } else {
    if (!/M\.flat_map/.test(rwstApplyRes)) {
      syncIssues.push("Relude_RWST.applyWithAppendLog (.res) does not sequence via M.flat_map");
    }
    if (/M\.apply/.test(rwstApplyRes)) {
      syncIssues.push("Relude_RWST.applyWithAppendLog (.res) still calls M.apply instead of threading state via M.flat_map");
    }
    if (/_s1/.test(rwstApplyRes)) {
      syncIssues.push("Relude_RWST.applyWithAppendLog (.res) still discards _s1");
    }
  }

  const rwstApplyMjs = extractBlock(
    rwstMjs,
    /\n  let applyWithAppendLog = /,
    /\n  let pureWithEmptyLog = /
  );
  if (!rwstApplyMjs) {
    syncIssues.push("let applyWithAppendLog not found in src/Relude_RWST.res.mjs");
  } else {
    if (!/M\.flat_map/.test(rwstApplyMjs)) {
      syncIssues.push("Relude_RWST.applyWithAppendLog (.res.mjs) does not use M.flat_map");
    }
    if (/M\.apply/.test(rwstApplyMjs)) {
      syncIssues.push("Relude_RWST.applyWithAppendLog (.res.mjs) still calls M.apply");
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "Relude_StateT.apply and Relude_RWST.applyWithAppendLog (.res & .res.mjs) thread state sequentially via M.flat_map + M.map"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 StateT & RWST Apply Model Checks ===");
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
    statet_monad_apply_coherence:
      "sat — counterexample: apply(u, v) runs v on initial s and discards u_state(s), disagreeing with bind(u, f => map(f, v))",
    statet_applicative_interchange:
      "sat — counterexample: apply(u, pure(y)) returns initial state s while apply(pure(f => f(y)), u) returns u_state(s)",
    statet_applicative_composition_and_sequencing:
      "sat — counterexample: 3-step composition / sequencing loses intermediate state mutations from u and v",
    rwst_monad_apply_coherence:
      "sat — counterexample: applyWithAppendLog runs rv on initial s and discards ru_state(r, s), disagreeing with bindWithAppendLog",
    rwst_applicative_interchange_and_composition:
      "sat — counterexample: RWST Interchange/Composition loses state mutations and produces stale logs",
    inner_monad_short_circuit_coherence:
      "sat — counterexample: when ff fails in M, fa is still eagerly invoked instead of short-circuiting",
  };

  const passDetails = {
    statet_monad_apply_coherence:
      "unsat (PROVED for all states and arbitrary StateT computations: apply(u, v) == bind(u, f => map(f, v)))",
    statet_applicative_interchange:
      "unsat (PROVED for all states, arbitrary u, and y: apply(u, pure(y)) == apply(pure(f => f(y)), u))",
    statet_applicative_composition_and_sequencing:
      "unsat (PROVED for all states and arbitrary u, v, w: Composition & u *> v *> w thread s -> s1 -> s2 -> s3)",
    rwst_monad_apply_coherence:
      "unsat (PROVED for all envs, states, and arbitrary RWST computations: applyWithAppendLog == bindWithAppendLog(f => map(f, _)))",
    rwst_applicative_interchange_and_composition:
      "unsat (PROVED for all envs, states, arbitrary ru, rv, rw, and Monoid logs: Interchange & Composition hold)",
    inner_monad_short_circuit_coherence:
      "unsat (PROVED for both StateT and RWST: failing ff in M never invokes fa)",
  };

  const expectedChecks = [
    "statet_monad_apply_coherence",
    "statet_applicative_interchange",
    "statet_applicative_composition_and_sequencing",
    "rwst_monad_apply_coherence",
    "rwst_applicative_interchange_and_composition",
    "inner_monad_short_circuit_coherence",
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
// 3. Real-code runtime checks against compiled .res.mjs modules
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

const IntListState = StateT.State.WithState({});
const push = (x) =>
  IntListState.map(
    () => x,
    StateT.State.modify((xs) => ({ hd: x, tl: xs }))
  );
const IntState = StateT.State.WithState({});

// 3.1 real_statet_sequencing_and_monad_coherence
{
  const issues = [];

  // Stack.push(1) *> Stack.push(2) *> Stack.push(3)
  const seq = IntListState.applySecond(
    IntListState.applySecond(push(1), push(2)),
    push(3)
  );
  const [seqVal, seqList] = IntListState.runStateT(0, seq);
  const seqArr = listToArray(seqList);
  if (seqVal !== 3 || !deepEqual(seqArr, [3, 2, 1])) {
    issues.push(
      `push(1) *> push(2) *> push(3): expected (3, [3,2,1]), got (${seqVal}, ${JSON.stringify(seqArr)})`
    );
  }

  // push(1) <* push(2)
  const firstRes = IntListState.runStateT(
    0,
    IntListState.applyFirst(push(1), push(2))
  );
  if (firstRes[0] !== 1 || !deepEqual(listToArray(firstRes[1]), [2, 1])) {
    issues.push(
      `push(1) <* push(2): expected (1, [2,1]), got (${firstRes[0]}, ${JSON.stringify(listToArray(firstRes[1]))})`
    );
  }

  // map2 with stateful computations
  const addAndRead = IntState.map2(
    (a, b) => a * 100 + b,
    IntState.modify((s) => s + 10),
    IntState.modify((s) => s * 2)
  );
  const map2Res = IntState.runStateT(5, addAndRead);
  // s=5 -> +10 => (15, 15) -> *2 => (30, 30) -> (1530, 30)
  if (!deepEqual(map2Res, [1530, 30])) {
    issues.push(`map2: expected [1530, 30], got ${JSON.stringify(map2Res)}`);
  }

  // Monad-Apply coherence: apply(ff, fa) == bind(ff, f => map(f, fa))
  const ff = {
    TAG: "StateT",
    _0: (s) => [(x) => x + s * 10, s + 3],
  };
  const fa = {
    TAG: "StateT",
    _0: (s) => [s * 2, s * 5],
  };
  for (const s0 of [-4, 0, 1, 7]) {
    const viaApply = IntState.runStateT(s0, IntState.apply(ff, fa));
    const viaBind = IntState.runStateT(
      s0,
      IntState.bind(ff, (f) => IntState.map(f, fa))
    );
    if (!deepEqual(viaApply, viaBind)) {
      issues.push(
        `coherence s0=${s0}: apply=${JSON.stringify(viaApply)} != bind=${JSON.stringify(viaBind)}`
      );
    }
  }

  record(
    "real",
    "real_statet_sequencing_and_monad_coherence",
    issues.length === 0,
    issues.length === 0
      ? "*>, <*, map2, and Monad-Apply coherence all thread state sequentially"
      : issues.join("; ")
  );
}

// 3.2 real_statet_applicative_laws
{
  const issues = [];
  const u = {
    TAG: "StateT",
    _0: (s) => [(x) => x + s, s + 10],
  };
  const v = {
    TAG: "StateT",
    _0: (s) => [(x) => x * (s + 1), s * 2],
  };
  const w = {
    TAG: "StateT",
    _0: (s) => [s - 3, s + 5],
  };
  const id = (x) => x;
  const compose = (f) => (g) => (x) => f(g(x));

  for (const s0 of [-2, 0, 3, 11]) {
    // Identity: apply(pure(id), w) == w
    const idLhs = IntState.runStateT(s0, IntState.apply(IntState.pure(id), w));
    const idRhs = IntState.runStateT(s0, w);
    if (!deepEqual(idLhs, idRhs)) {
      issues.push(`Identity s0=${s0}: ${JSON.stringify(idLhs)} != ${JSON.stringify(idRhs)}`);
    }

    // Homomorphism: apply(pure(f), pure(y)) == pure(f(y))
    const f = (x) => x * 3 + 1;
    const homLhs = IntState.runStateT(s0, IntState.apply(IntState.pure(f), IntState.pure(7)));
    const homRhs = IntState.runStateT(s0, IntState.pure(f(7)));
    if (!deepEqual(homLhs, homRhs)) {
      issues.push(`Homomorphism s0=${s0}: ${JSON.stringify(homLhs)} != ${JSON.stringify(homRhs)}`);
    }

    // Interchange: apply(u, pure(y)) == apply(pure(f => f(y)), u)
    const y = 42;
    const icLhs = IntState.runStateT(s0, IntState.apply(u, IntState.pure(y)));
    const icRhs = IntState.runStateT(
      s0,
      IntState.apply(IntState.pure((fn) => fn(y)), u)
    );
    if (!deepEqual(icLhs, icRhs)) {
      issues.push(
        `Interchange s0=${s0}: apply(u, pure(42))=${JSON.stringify(icLhs)} != apply(pure($ 42), u)=${JSON.stringify(icRhs)}`
      );
    }

    // Composition: pure(compose) <*> u <*> v <*> w == u <*> (v <*> w)
    const compLhs = IntState.runStateT(
      s0,
      IntState.apply(
        IntState.apply(
          IntState.apply(IntState.pure(compose), u),
          v
        ),
        w
      )
    );
    const compRhs = IntState.runStateT(
      s0,
      IntState.apply(u, IntState.apply(v, w))
    );
    if (!deepEqual(compLhs, compRhs)) {
      issues.push(
        `Composition s0=${s0}: LHS=${JSON.stringify(compLhs)} != RHS=${JSON.stringify(compRhs)}`
      );
    }
  }

  record(
    "real",
    "real_statet_applicative_laws",
    issues.length === 0,
    issues.length === 0
      ? "Identity, Homomorphism, Interchange, and Composition hold across all test states"
      : issues.join("; ")
  );
}

// 3.3 real_statet_inner_monad_short_circuit
{
  const issues = [];
  const StateOpt = StateT.WithMonad(Option.Monad);

  let faCalls = 0;
  const failF = { TAG: "StateT", _0: (_s) => undefined }; // Option.None
  const countA = {
    TAG: "StateT",
    _0: (s) => {
      faCalls++;
      return [s * 2, s + 1];
    },
  };

  const resFail = StateOpt.runStateT(10, StateOpt.apply(failF, countA));
  if (resFail !== undefined) {
    issues.push(`expected None when ff fails, got ${JSON.stringify(resFail)}`);
  }
  if (faCalls !== 0) {
    issues.push(`expected fa to be invoked 0 times when ff returns None, got ${faCalls}`);
  }

  // When ff succeeds, fa must receive s1 = 15, not s0 = 10
  let seenState = null;
  const okF = {
    TAG: "StateT",
    _0: (s) => [(x) => x + 1, s + 5],
  };
  const trackA = {
    TAG: "StateT",
    _0: (s) => {
      seenState = s;
      return [s * 10, s + 2];
    },
  };
  const resOk = StateOpt.runStateT(10, StateOpt.apply(okF, trackA));
  if (seenState !== 15 || !deepEqual(resOk, [151, 17])) {
    issues.push(
      `when ff succeeds: expected seenState=15 and [151, 17], got seenState=${seenState} and ${JSON.stringify(resOk)}`
    );
  }

  record(
    "real",
    "real_statet_inner_monad_short_circuit",
    issues.length === 0,
    issues.length === 0
      ? "StateT(Option) short-circuits fa on None (0 calls) and passes s1 on Some"
      : issues.join("; ")
  );
}

// Helper for RWST over Identity & Option with List<string> log
const StringListLog = WriterT.WriterLog.List.WithEntry({});
const RWSId = RWST.WithMonad(Identity.Monad);
const RWSInst = RWSId.WithEnvAndStateAndLog({})({})(StringListLog);
const mkRWS = (fn) => ({ TAG: "RWST", _0: fn });
const mkRWSRes = (a, s, logArr) => {
  let lst = 0;
  for (let i = logArr.length - 1; i >= 0; i--) {
    lst = { hd: logArr[i], tl: lst };
  }
  return { TAG: "RWSResult", _0: a, _1: s, _2: lst };
};
const unpackRWS = (res) => [res._0, res._1, listToArray(res._2)];

// 3.4 real_rwst_state_log_threading_and_coherence
{
  const issues = [];

  const step1 = mkRWS((r, s) =>
    mkRWSRes((x) => x + r, s + 10, [`f(r=${r},s=${s})`])
  );
  const step2 = mkRWS((r, s) =>
    mkRWSRes(s * r, s * 2, [`a(r=${r},s=${s})`])
  );

  // s0=5, r=3:
  // step1 -> (x => x+3, s1=15, ["f(r=3,s=5)"])
  // step2 on (3, 15) -> (45, s2=30, ["a(r=3,s=15)"])
  // result -> (48, 30, ["f(r=3,s=5)", "a(r=3,s=15)"])
  const applyRes = unpackRWS(RWSInst.runRWST(3, 5, RWSInst.apply(step1, step2)));
  const bindRes = unpackRWS(
    RWSInst.runRWST(
      3,
      5,
      RWSInst.bind(step1, (f) => RWSInst.map(f, step2))
    )
  );
  const expected = [48, 30, ["f(r=3,s=5)", "a(r=3,s=15)"]];
  if (!deepEqual(applyRes, expected)) {
    issues.push(
      `RWST.apply: expected ${JSON.stringify(expected)}, got ${JSON.stringify(applyRes)}`
    );
  }
  if (!deepEqual(applyRes, bindRes)) {
    issues.push(
      `RWST coherence: apply=${JSON.stringify(applyRes)} != bind=${JSON.stringify(bindRes)}`
    );
  }

  // *> sequencing with 3 steps
  const inc = (tag) =>
    mkRWS((r, s) => mkRWSRes(s + r, s + r, [`${tag}:${s}->${s + r}`]));
  const seq3 = unpackRWS(
    RWSInst.runRWST(
      2,
      1,
      RWSInst.applySecond(RWSInst.applySecond(inc("a"), inc("b")), inc("c"))
    )
  );
  const expectedSeq3 = [7, 7, ["a:1->3", "b:3->5", "c:5->7"]];
  if (!deepEqual(seq3, expectedSeq3)) {
    issues.push(
      `RWST *> 3-step: expected ${JSON.stringify(expectedSeq3)}, got ${JSON.stringify(seq3)}`
    );
  }

  record(
    "real",
    "real_rwst_state_log_threading_and_coherence",
    issues.length === 0,
    issues.length === 0
      ? "RWST apply, *>, and Monad-Apply coherence thread state, env, and logs sequentially"
      : issues.join("; ")
  );
}

// 3.5 real_rwst_applicative_laws_and_short_circuit
{
  const issues = [];
  const u = mkRWS((r, s) =>
    mkRWSRes((x) => x + r + s, s + 4, [`u:${s}`])
  );
  const v = mkRWS((r, s) =>
    mkRWSRes((x) => x * 2 + r, s * 3, [`v:${s}`])
  );
  const w = mkRWS((r, s) =>
    mkRWSRes(s - r, s + 1, [`w:${s}`])
  );
  const compose = (f) => (g) => (x) => f(g(x));

  for (const [r, s0] of [
    [2, 0],
    [3, 5],
    [-1, 4],
  ]) {
    // Interchange
    const y = 10;
    const icLhs = unpackRWS(
      RWSInst.runRWST(r, s0, RWSInst.apply(u, RWSInst.pure(y)))
    );
    const icRhs = unpackRWS(
      RWSInst.runRWST(r, s0, RWSInst.apply(RWSInst.pure((f) => f(y)), u))
    );
    if (!deepEqual(icLhs, icRhs)) {
      issues.push(
        `RWST Interchange (r=${r},s=${s0}): ${JSON.stringify(icLhs)} != ${JSON.stringify(icRhs)}`
      );
    }

    // Composition
    const compLhs = unpackRWS(
      RWSInst.runRWST(
        r,
        s0,
        RWSInst.apply(
          RWSInst.apply(
            RWSInst.apply(RWSInst.pure(compose), u),
            v
          ),
          w
        )
      )
    );
    const compRhs = unpackRWS(
      RWSInst.runRWST(r, s0, RWSInst.apply(u, RWSInst.apply(v, w)))
    );
    if (!deepEqual(compLhs, compRhs)) {
      issues.push(
        `RWST Composition (r=${r},s=${s0}): ${JSON.stringify(compLhs)} != ${JSON.stringify(compRhs)}`
      );
    }
  }

  // Short-circuit over Option.Monad
  const RWSOpt = RWST.WithMonad(Option.Monad);
  const RWSOptInst = RWSOpt.WithEnvAndStateAndLog({})({})(StringListLog);
  let rwstFaCalls = 0;
  const failRWS = mkRWS((_r, _s) => undefined);
  const countRWS = mkRWS((_r, s) => {
    rwstFaCalls++;
    return mkRWSRes(s, s + 1, ["a"]);
  });
  const optRes = RWSOptInst.runRWST(1, 10, RWSOptInst.apply(failRWS, countRWS));
  if (optRes !== undefined || rwstFaCalls !== 0) {
    issues.push(
      `RWST(Option) short-circuit: expected None & 0 calls, got ${JSON.stringify(optRes)} & ${rwstFaCalls} calls`
    );
  }

  record(
    "real",
    "real_rwst_applicative_laws_and_short_circuit",
    issues.length === 0,
    issues.length === 0
      ? "RWST Interchange, Composition, and Option short-circuiting all hold"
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
