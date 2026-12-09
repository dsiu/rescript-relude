#!/usr/bin/env node
/**
 * Formal verification suite for Relude_AsyncResult.apply (6x6 state matrix).
 *
 * Sync commit: 240f0a1 (fix(async-result): return Loading for (Loading, Complete/Reloading Ok) in apply)
 * Covers:
 *   - src/Relude_AsyncResult.res:407-448 (compiled to src/Relude_AsyncResult.res.mjs:304-405)
 *   - src/Relude_AsyncData.res:417-438 (reference homomorphism)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as AsyncResult from "../../src/Relude_AsyncResult.res.mjs";
import * as AsyncData from "../../src/Relude_AsyncData.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const arResPath = path.join(repoRoot, "src/Relude_AsyncResult.res");
const arMjsPath = path.join(repoRoot, "src/Relude_AsyncResult.res.mjs");
const smtPath = path.join(__dirname, "async_result_apply.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractApplyRes(src) {
  const match = src.match(/let apply:[\s\S]*?(?=\n@ocaml\.doc|\nlet pure)/);
  return match ? match[0] : null;
}

function extractApplyMjs(src) {
  const match = src.match(/function apply\(ff, fa\) \{[\s\S]*?\n\}/);
  return match ? match[0] : null;
}

function classifyAR(val) {
  if (val === "Init") return { state: "Init" };
  if (val === "Loading") return { state: "Loading" };
  if (typeof val === "object" && val !== null) {
    if (val.TAG === "Reloading") {
      if (val._0?.TAG === "Ok") return { state: "ReloadingOk", value: val._0._0 };
      if (val._0?.TAG === "Error") return { state: "ReloadingError", value: val._0._0 };
    }
    if (val.TAG === "Complete") {
      if (val._0?.TAG === "Ok") return { state: "CompleteOk", value: val._0._0 };
      if (val._0?.TAG === "Error") return { state: "CompleteError", value: val._0._0 };
    }
  }
  return { state: "Unknown", raw: val };
}

function classifyAD(val) {
  if (val === "Init") return { state: "Init" };
  if (val === "Loading") return { state: "Loading" };
  if (typeof val === "object" && val !== null) {
    if (val.TAG === "Reloading") return { state: "Reloading", value: val._0 };
    if (val.TAG === "Complete") return { state: "Complete", value: val._0 };
  }
  return { state: "Unknown", raw: val };
}

function forgetOkAR(val) {
  const c = classifyAR(val);
  switch (c.state) {
    case "Init":
      return AsyncData.init;
    case "Loading":
      return AsyncData.loading;
    case "ReloadingOk":
      return AsyncData.reloading(c.value);
    case "CompleteOk":
      return AsyncData.complete(c.value);
    default:
      throw new Error(`forgetOkAR called on non-Ok state: ${JSON.stringify(c)}`);
  }
}

function arEqual(a, b) {
  const ca = classifyAR(a);
  const cb = classifyAR(b);
  return ca.state === cb.state && ca.value === cb.value;
}

function adEqual(a, b) {
  const ca = classifyAD(a);
  const cb = classifyAD(b);
  return ca.state === cb.state && ca.value === cb.value;
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const arRes = fs.readFileSync(arResPath, "utf8");
  const arMjs = fs.readFileSync(arMjsPath, "utf8");
  const syncIssues = [];

  if (typeof AsyncResult.apply !== "function") {
    syncIssues.push("Relude_AsyncResult.apply export is missing or not a function");
  }

  const applyRes = extractApplyRes(arRes);
  if (!applyRes) {
    syncIssues.push("apply not found in src/Relude_AsyncResult.res");
  } else {
    if (!/\|\s*\(Loading,\s*Reloading\(Ok\(_\)\)\)\s*=>\s*Loading/.test(applyRes)) {
      syncIssues.push(
        "apply (.res) does not map (Loading, Reloading(Ok(_))) => Loading"
      );
    }
    if (!/\|\s*\(Loading,\s*Complete\(Ok\(_\)\)\)\s*=>\s*Loading/.test(applyRes)) {
      syncIssues.push(
        "apply (.res) does not map (Loading, Complete(Ok(_))) => Loading"
      );
    }
    if (/\|\s*\(Loading,\s*(?:Reloading|Complete)\(Ok\(_\)\)\)\s*=>\s*Init/.test(applyRes)) {
      syncIssues.push(
        "apply (.res) still maps (Loading, Reloading/Complete(Ok(_))) => Init"
      );
    }
  }

  const applyMjs = extractApplyMjs(arMjs);
  if (!applyMjs) {
    syncIssues.push("function apply not found in src/Relude_AsyncResult.res.mjs");
  } else {
    // Extract the Loading branch (the else branch of `if (ff === "Init")` up to the end of `if (typeof ff !== "object")`)
    const loadingBranchMatch = applyMjs.match(
      /if \(ff === "Init"\) \{[\s\S]*?\} else (if \(typeof fa !== "object"\)[\s\S]*?)\n  \}/
    );
    if (!loadingBranchMatch) {
      syncIssues.push("Loading branch not found in compiled function apply (.res.mjs)");
    } else {
      const loadingBranch = loadingBranchMatch[1];
      if (/return "Init"/.test(loadingBranch)) {
        syncIssues.push(
          'apply (.res.mjs) Loading branch still returns "Init" instead of "Loading"'
        );
      }
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_AsyncResult.{res,res.mjs} apply returns Loading for (Loading, Reloading(Ok(_))) and (Loading, Complete(Ok(_)))"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 AsyncResult.apply 6x6 Matrix Proofs ===");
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
    error_precedence:
      "sat — counterexample: error precedence violated in 6x6 apply matrix",
    async_data_homomorphism:
      "sat — counterexample: (Loading, Reloading(Ok(_))) or (Loading, Complete(Ok(_))) returns Init, disagreeing with AsyncData.apply => Loading",
    state_lattice_and_symmetry:
      "sat — counterexample: (Loading, Complete(Ok(_))) => Init != Loading = (Complete(Ok(_)), Loading), violating meet semilattice and symmetry",
    applicative_identity:
      "sat — counterexample: apply(pure(id), v) != v",
    applicative_interchange:
      "sat — counterexample: u = Loading yields apply(Loading, pure(y)) = Init != Loading = apply(pure(f => f(y)), Loading)",
    applicative_composition:
      "sat — counterexample: triple (Loading, Init, Complete(Ok)) violates apply(apply(apply(pure(compose), u), v), w) = apply(u, apply(v, w))",
  };

  const passDetails = {
    error_precedence:
      "unsat (PROVED over all 36 pairs with symbolic payloads: left error always wins, right error propagates when left is non-error)",
    async_data_homomorphism:
      "unsat (PROVED over all 16 error-free pairs: forgetOk(AsyncResult.apply(ff, fa)) == AsyncData.apply(forgetOk(ff), forgetOk(fa)))",
    state_lattice_and_symmetry:
      "unsat (PROVED over all 16 error-free pairs: meet in Loading < Init < Reloading(Ok) < Complete(Ok) and symmetric constructor tags)",
    applicative_identity:
      "unsat (PROVED over all 6 states with symbolic payloads: apply(pure(id), v) == v)",
    applicative_interchange:
      "unsat (PROVED over all 6 states with symbolic payloads: apply(u, pure(y)) == apply(pure(f => f(y)), u))",
    applicative_composition:
      "unsat (PROVED over all 216 triples with symbolic payloads: apply(apply(apply(pure(compose), u), v), w) == apply(u, apply(v, w)))",
  };

  const expectedChecks = [
    "error_precedence",
    "async_data_homomorphism",
    "state_lattice_and_symmetry",
    "applicative_identity",
    "applicative_interchange",
    "applicative_composition",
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
// 3. Real-code runtime checks against compiled src/Relude_AsyncResult.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

const add10 = (x) => x + 10;
const mul3 = (x) => x * 3;
const idFn = (x) => x;
const composeFn = (f) => (g) => (x) => f(g(x));

const fnStates = [
  { name: "Init", val: AsyncResult.init },
  { name: "Loading", val: AsyncResult.loading },
  { name: "Reloading(Ok)", val: AsyncResult.reloadingOk(add10) },
  { name: "Reloading(Error)", val: AsyncResult.reloadingError("e1") },
  { name: "Complete(Ok)", val: AsyncResult.completeOk(add10) },
  { name: "Complete(Error)", val: AsyncResult.completeError("e1") },
];

const argStates = [
  { name: "Init", val: AsyncResult.init },
  { name: "Loading", val: AsyncResult.loading },
  { name: "Reloading(Ok)", val: AsyncResult.reloadingOk(5) },
  { name: "Reloading(Error)", val: AsyncResult.reloadingError("e2") },
  { name: "Complete(Ok)", val: AsyncResult.completeOk(5) },
  { name: "Complete(Error)", val: AsyncResult.completeError("e2") },
];

// 3.1 real_exhaustive_36_matrix
{
  const expectedSpec = {
    "Init|Init": AsyncResult.init,
    "Init|Loading": AsyncResult.loading,
    "Init|Reloading(Ok)": AsyncResult.init,
    "Init|Reloading(Error)": AsyncResult.reloadingError("e2"),
    "Init|Complete(Ok)": AsyncResult.init,
    "Init|Complete(Error)": AsyncResult.completeError("e2"),

    "Loading|Init": AsyncResult.loading,
    "Loading|Loading": AsyncResult.loading,
    "Loading|Reloading(Ok)": AsyncResult.loading,
    "Loading|Reloading(Error)": AsyncResult.reloadingError("e2"),
    "Loading|Complete(Ok)": AsyncResult.loading,
    "Loading|Complete(Error)": AsyncResult.completeError("e2"),

    "Reloading(Ok)|Init": AsyncResult.init,
    "Reloading(Ok)|Loading": AsyncResult.loading,
    "Reloading(Ok)|Reloading(Ok)": AsyncResult.reloadingOk(15),
    "Reloading(Ok)|Reloading(Error)": AsyncResult.reloadingError("e2"),
    "Reloading(Ok)|Complete(Ok)": AsyncResult.reloadingOk(15),
    "Reloading(Ok)|Complete(Error)": AsyncResult.completeError("e2"),

    "Reloading(Error)|Init": AsyncResult.reloadingError("e1"),
    "Reloading(Error)|Loading": AsyncResult.reloadingError("e1"),
    "Reloading(Error)|Reloading(Ok)": AsyncResult.reloadingError("e1"),
    "Reloading(Error)|Reloading(Error)": AsyncResult.reloadingError("e1"),
    "Reloading(Error)|Complete(Ok)": AsyncResult.reloadingError("e1"),
    "Reloading(Error)|Complete(Error)": AsyncResult.reloadingError("e1"),

    "Complete(Ok)|Init": AsyncResult.init,
    "Complete(Ok)|Loading": AsyncResult.loading,
    "Complete(Ok)|Reloading(Ok)": AsyncResult.reloadingOk(15),
    "Complete(Ok)|Reloading(Error)": AsyncResult.reloadingError("e2"),
    "Complete(Ok)|Complete(Ok)": AsyncResult.completeOk(15),
    "Complete(Ok)|Complete(Error)": AsyncResult.completeError("e2"),

    "Complete(Error)|Init": AsyncResult.completeError("e1"),
    "Complete(Error)|Loading": AsyncResult.completeError("e1"),
    "Complete(Error)|Reloading(Ok)": AsyncResult.completeError("e1"),
    "Complete(Error)|Reloading(Error)": AsyncResult.completeError("e1"),
    "Complete(Error)|Complete(Ok)": AsyncResult.completeError("e1"),
    "Complete(Error)|Complete(Error)": AsyncResult.completeError("e1"),
  };

  const issues = [];
  for (const ff of fnStates) {
    for (const fa of argStates) {
      const key = `${ff.name}|${fa.name}`;
      const actual = AsyncResult.apply(ff.val, fa.val);
      const expected = expectedSpec[key];
      if (!arEqual(actual, expected)) {
        issues.push(
          `(${ff.name}, ${fa.name}): expected ${JSON.stringify(classifyAR(expected))}, got ${JSON.stringify(classifyAR(actual))}`
        );
      }
    }
  }

  record(
    "real",
    "real_exhaustive_36_matrix",
    issues.length === 0,
    issues.length === 0
      ? "all 36/36 (ff, fa) combinations match the 6x6 specification"
      : `${issues.length} mismatches: ${issues.join("; ")}`
  );
}

// 3.2 real_async_data_homomorphism
{
  const okFnStates = fnStates.filter((s) => !s.name.includes("Error"));
  const okArgStates = argStates.filter((s) => !s.name.includes("Error"));
  const issues = [];

  for (const ff of okFnStates) {
    for (const fa of okArgStates) {
      const lhs = forgetOkAR(AsyncResult.apply(ff.val, fa.val));
      const rhs = AsyncData.apply(forgetOkAR(ff.val), forgetOkAR(fa.val));
      if (!adEqual(lhs, rhs)) {
        issues.push(
          `(${ff.name}, ${fa.name}): forgetOk(AR.apply)=${JSON.stringify(classifyAD(lhs))} != AD.apply=${JSON.stringify(classifyAD(rhs))}`
        );
      }
    }
  }

  record(
    "real",
    "real_async_data_homomorphism",
    issues.length === 0,
    issues.length === 0
      ? "all 16/16 error-free pairs satisfy forgetOk(AsyncResult.apply) == AsyncData.apply(forgetOk)"
      : `${issues.length} mismatches: ${issues.join("; ")}`
  );
}

// 3.3 real_error_free_symmetry
{
  const okFnStates = fnStates.filter((s) => !s.name.includes("Error"));
  const okArgStates = argStates.filter((s) => !s.name.includes("Error"));
  const issues = [];

  for (let i = 0; i < okFnStates.length; i++) {
    for (let j = 0; j < okArgStates.length; j++) {
      const fwd = classifyAR(AsyncResult.apply(okFnStates[i].val, okArgStates[j].val));
      const rev = classifyAR(AsyncResult.apply(okFnStates[j].val, okArgStates[i].val));
      if (fwd.state !== rev.state) {
        issues.push(
          `(${okFnStates[i].name}, ${okArgStates[j].name}) => ${fwd.state} != ${rev.state} <= (${okFnStates[j].name}, ${okArgStates[i].name})`
        );
      }
    }
  }

  record(
    "real",
    "real_error_free_symmetry",
    issues.length === 0,
    issues.length === 0
      ? "all 16/16 error-free pairs have symmetric result state tags"
      : `${issues.length} asymmetries: ${issues.join("; ")}`
  );
}

// 3.4 real_applicative_laws (Identity: 6, Interchange: 6, Composition: 216)
{
  const issues = [];

  // Identity: apply(pure(id), v) == v
  for (const v of argStates) {
    const res = AsyncResult.apply(AsyncResult.pure(idFn), v.val);
    if (!arEqual(res, v.val)) {
      issues.push(
        `identity(${v.name}): expected ${JSON.stringify(classifyAR(v.val))}, got ${JSON.stringify(classifyAR(res))}`
      );
    }
  }

  // Interchange: apply(u, pure(y)) == apply(pure(f => f(y)), u)
  for (const u of fnStates) {
    const lhs = AsyncResult.apply(u.val, AsyncResult.pure(5));
    const rhs = AsyncResult.apply(AsyncResult.pure((f) => f(5)), u.val);
    if (!arEqual(lhs, rhs)) {
      issues.push(
        `interchange(${u.name}): LHS=${JSON.stringify(classifyAR(lhs))} != RHS=${JSON.stringify(classifyAR(rhs))}`
      );
    }
  }

  // Composition: apply(apply(apply(pure(compose), u), v), w) == apply(u, apply(v, w))
  const uStates = [
    { name: "Init", val: AsyncResult.init },
    { name: "Loading", val: AsyncResult.loading },
    { name: "Reloading(Ok)", val: AsyncResult.reloadingOk(add10) },
    { name: "Reloading(Error)", val: AsyncResult.reloadingError("eu") },
    { name: "Complete(Ok)", val: AsyncResult.completeOk(add10) },
    { name: "Complete(Error)", val: AsyncResult.completeError("eu") },
  ];
  const vStates = [
    { name: "Init", val: AsyncResult.init },
    { name: "Loading", val: AsyncResult.loading },
    { name: "Reloading(Ok)", val: AsyncResult.reloadingOk(mul3) },
    { name: "Reloading(Error)", val: AsyncResult.reloadingError("ev") },
    { name: "Complete(Ok)", val: AsyncResult.completeOk(mul3) },
    { name: "Complete(Error)", val: AsyncResult.completeError("ev") },
  ];
  const wStates = [
    { name: "Init", val: AsyncResult.init },
    { name: "Loading", val: AsyncResult.loading },
    { name: "Reloading(Ok)", val: AsyncResult.reloadingOk(7) },
    { name: "Reloading(Error)", val: AsyncResult.reloadingError("ew") },
    { name: "Complete(Ok)", val: AsyncResult.completeOk(7) },
    { name: "Complete(Error)", val: AsyncResult.completeError("ew") },
  ];

  let compMismatches = 0;
  for (const u of uStates) {
    for (const v of vStates) {
      for (const w of wStates) {
        const lhs = AsyncResult.apply(
          AsyncResult.apply(
            AsyncResult.apply(AsyncResult.pure(composeFn), u.val),
            v.val
          ),
          w.val
        );
        const rhs = AsyncResult.apply(u.val, AsyncResult.apply(v.val, w.val));
        if (!arEqual(lhs, rhs)) {
          compMismatches++;
          if (compMismatches <= 3) {
            issues.push(
              `composition(${u.name}, ${v.name}, ${w.name}): LHS=${JSON.stringify(classifyAR(lhs))} != RHS=${JSON.stringify(classifyAR(rhs))}`
            );
          }
        }
      }
    }
  }
  if (compMismatches > 3) {
    issues.push(`...and ${compMismatches - 3} more composition mismatches`);
  }

  record(
    "real",
    "real_applicative_laws",
    issues.length === 0,
    issues.length === 0
      ? "Identity (6/6), Interchange (6/6), and Composition (216/216) all hold at runtime"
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
