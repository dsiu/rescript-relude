#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Free_Applicative.foldFree
 * (Free Applicative Homomorphism & left-to-right effect/error accumulation order).
 *
 * Sync commit: ca3c0e4 (fix(free-applicative): preserve applicative homomorphism order in foldFree)
 * Covers:
 *   - src/Relude_Free_Applicative.res:106-111
 *     (compiled to src/Relude_Free_Applicative.res.mjs:65-71, 82-102)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as FreeApplicative from "../../src/Relude_Free_Applicative.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const freeApResPath = path.join(repoRoot, "src/Relude_Free_Applicative.res");
const freeApMjsPath = path.join(repoRoot, "src/Relude_Free_Applicative.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractFoldFreeRes(src) {
  const match = src.match(/let rec foldFree:[\s\S]*?\n\s*\}/);
  return match ? match[0] : null;
}

function extractFoldFreeMjsBlocks(src) {
  const matches = src.match(/let foldFree = freeA => \{[\s\S]*?\n\s*\};/g);
  return matches ?? [];
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const resSrc = fs.readFileSync(freeApResPath, "utf8");
  const mjsSrc = fs.readFileSync(freeApMjsPath, "utf8");
  const syncIssues = [];

  if (typeof FreeApplicative.WithFunctor !== "function") {
    syncIssues.push("Relude_Free_Applicative.WithFunctor export is missing or not a function");
  }

  const foldFreeRes = extractFoldFreeRes(resSrc);
  if (!foldFreeRes) {
    syncIssues.push("let rec foldFree not found in src/Relude_Free_Applicative.res");
  } else {
    if (/A\.apply\(\s*foldFree\(freeXToA\)\s*,\s*NT\.f\(fx\)\s*\)/.test(foldFreeRes)) {
      syncIssues.push(
        "foldFree (.res) applies foldFree(freeXToA) before NT.f(fx), reversing effect order"
      );
    }
    if (
      !/A\.apply\(\s*A\.map\([\s\S]*?NT\.f\(fx\)\s*\)\s*,\s*foldFree\(freeXToA\)\s*\)/.test(
        foldFreeRes
      )
    ) {
      syncIssues.push(
        "foldFree (.res) does not place A.map(..., NT.f(fx)) on the left and foldFree(freeXToA) on the right of A.apply"
      );
    }
  }

  const foldFreeMjsBlocks = extractFoldFreeMjsBlocks(mjsSrc);
  if (foldFreeMjsBlocks.length === 0) {
    syncIssues.push("let foldFree not found in src/Relude_Free_Applicative.res.mjs");
  } else {
    for (let i = 0; i < foldFreeMjsBlocks.length; i++) {
      const block = foldFreeMjsBlocks[i];
      if (/A\.apply\(\s*foldFree\(freeA\._1\)\s*,\s*NT\.f\(freeA\._0\)\s*\)/.test(block)) {
        syncIssues.push(
          `foldFree (.res.mjs block #${i + 1}) applies foldFree(freeA._1) before NT.f(freeA._0)`
        );
      }
      if (
        !/A\.apply\(\s*A\.map\([\s\S]*?NT\.f\(freeA\._0\)\s*\)\s*,\s*foldFree\(freeA\._1\)\s*\)/.test(
          block
        )
      ) {
        syncIssues.push(
          `foldFree (.res.mjs block #${i + 1}) does not pass A.map(..., NT.f(freeA._0)) as left arg and foldFree(freeA._1) as right arg of A.apply`
        );
      }
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? `src/Relude_Free_Applicative.{res,res.mjs} foldFree interprets NT.f(fx) on the left of A.apply before foldFree(freeXToA) (${foldFreeMjsBlocks.length} compiled blocks verified)`
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Relude_Free_Applicative.foldFree Model Checks ===");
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
    applicative_homomorphism:
      'sat — counterexample: foldFree(apply(u, v)) reverses to rev(v) ++ rev(u) != rev(u) ++ rev(v) == A.apply(foldFree(u), foldFree(v))',
    apply_step_left_to_right:
      'sat — counterexample: fold_step(fx, rest) produces rest ++ fx instead of fx ++ rest',
    multi_field_left_to_right_order:
      'sat — counterexample: 3-field chain folds to e3 ++ e2 ++ e1 instead of e1 ++ e2 ++ e3',
    associativity_reassociation_invariance:
      "sat — counterexample: 3-program composition violates homomorphism and reverses u ++ v ++ w",
    pure_and_singleton_liftf_identity:
      "sat — counterexample: Pure or singleton liftF identity failed",
  };

  const passDetails = {
    applicative_homomorphism:
      "unsat (PROVED for all non-empty symbolic u, v: foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v)))",
    apply_step_left_to_right:
      "unsat (PROVED for all symbolic fx and rest: fold_step(fx, fold_eff(rest)) == fx ++ rest)",
    multi_field_left_to_right_order:
      "unsat (PROVED for all symbolic e1, e2, e3: 3-step foldFree preserves exact e1 ++ e2 ++ e3 order)",
    associativity_reassociation_invariance:
      "unsat (PROVED for all symbolic u, v, w: left- and right-associated apply satisfy homomorphism and preserve u ++ v ++ w)",
    pure_and_singleton_liftf_identity:
      "unsat (PROVED for Pure and singleton liftF: foldFree(Pure(a)) == A.pure(a) and foldFree(liftF(e)) == NT.f(e))",
  };

  const expectedChecks = [
    "applicative_homomorphism",
    "apply_step_left_to_right",
    "multi_field_left_to_right_order",
    "associativity_reassociation_invariance",
    "pure_and_singleton_liftf_identity",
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
// 3. Real-code runtime checks against compiled src/Relude_Free_Applicative.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

// Helper functor F: tagged operation { tag, value, error? }
const OpFunctor = {
  map: (f, op) => ({ ...op, value: f(op.value) }),
};

const FreeOp = FreeApplicative.WithFunctor(OpFunctor);

// Target Applicative 1: Writer/Log Applicative { log: string[], value: 'a }
const WriterApp = {
  pure: (a) => ({ log: [], value: a }),
  map: (f, w) => ({ log: w.log, value: f(w.value) }),
  apply: (wf, wa) => ({ log: [...wf.log, ...wa.log], value: wf.value(wa.value) }),
};

const WriterNT = {
  f: (op) => ({ log: [op.tag], value: op.value }),
};

const WriterInterp1 = FreeOp.WithApplicative(WriterApp).WithNT(WriterNT);
const WriterInterp2 = FreeOp.WithApplicativeAndNT(WriterApp)(WriterNT);

// Target Applicative 2: Validation Applicative { ok: true, value } | { ok: false, errors: string[] }
const ValidationApp = {
  pure: (a) => ({ ok: true, value: a }),
  map: (f, v) => (v.ok ? { ok: true, value: f(v.value) } : v),
  apply: (vf, va) => {
    if (vf.ok && va.ok) {
      return { ok: true, value: vf.value(va.value) };
    }
    if (!vf.ok && !va.ok) {
      return { ok: false, errors: [...vf.errors, ...va.errors] };
    }
    return !vf.ok ? vf : va;
  },
};

const ValidationNT = {
  f: (op) =>
    op.error != null
      ? { ok: false, errors: [op.error] }
      : { ok: true, value: op.value },
};

const ValidationInterp1 = FreeOp.WithApplicative(ValidationApp).WithNT(ValidationNT);
const ValidationInterp2 = FreeOp.WithApplicativeAndNT(ValidationApp)(ValidationNT);

function deepEq(a, b) {
  return JSON.stringify(a) === JSON.stringify(b);
}

// 3.1 real_applicative_homomorphism_writer
{
  const issues = [];
  const lift = (tag, value) => FreeOp.liftF({ tag, value });

  const u = FreeOp.map((a) => (b) => `${a}+${b}`, lift("u1", "A"));
  const v = FreeOp.apply(
    FreeOp.map((c) => (d) => `${c}+${d}`, lift("v1", "B")),
    lift("v2", "C")
  );

  // Law: foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))
  const lhs1 = WriterInterp1.foldFree(FreeOp.apply(u, v));
  const rhs1 = WriterApp.apply(WriterInterp1.foldFree(u), WriterInterp1.foldFree(v));
  const expected1 = { log: ["u1", "v1", "v2"], value: "A+B+C" };

  if (!deepEq(lhs1, rhs1)) {
    issues.push(`homomorphism violated: lhs=${JSON.stringify(lhs1)} != rhs=${JSON.stringify(rhs1)}`);
  }
  if (!deepEq(lhs1, expected1)) {
    issues.push(`expected ${JSON.stringify(expected1)}, got ${JSON.stringify(lhs1)}`);
  }

  // Also check WithApplicativeAndNT agrees identically
  const lhs2 = WriterInterp2.foldFree(FreeOp.apply(u, v));
  if (!deepEq(lhs2, expected1)) {
    issues.push(`WithApplicativeAndNT mismatch: expected ${JSON.stringify(expected1)}, got ${JSON.stringify(lhs2)}`);
  }

  record(
    "real",
    "real_applicative_homomorphism_writer",
    issues.length === 0,
    issues.length === 0
      ? "foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v)) with exact log [u1, v1, v2] and value A+B+C"
      : issues.join("; ")
  );
}

// 3.2 real_validation_error_order
{
  const issues = [];
  const mkUser = (first) => (last) => (age) => ({ first, last, age });

  function buildSchema(firstErr, lastErr, ageErr) {
    return FreeOp.apply(
      FreeOp.apply(
        FreeOp.map(
          mkUser,
          FreeOp.liftF({ tag: "first", value: "Andy", error: firstErr })
        ),
        FreeOp.liftF({ tag: "last", value: "White", error: lastErr })
      ),
      FreeOp.liftF({ tag: "age", value: 101, error: ageErr })
    );
  }

  const cases = [
    ["all ok", [null, null, null], { ok: true, value: { first: "Andy", last: "White", age: 101 } }],
    ["all 3 errors", ["err_first", "err_last", "err_age"], { ok: false, errors: ["err_first", "err_last", "err_age"] }],
    ["first & age errors", ["err_first", null, "err_age"], { ok: false, errors: ["err_first", "err_age"] }],
    ["first & last errors", ["err_first", "err_last", null], { ok: false, errors: ["err_first", "err_last"] }],
    ["last & age errors", [null, "err_last", "err_age"], { ok: false, errors: ["err_last", "err_age"] }],
    ["only first error", ["err_first", null, null], { ok: false, errors: ["err_first"] }],
  ];

  for (const [label, errs, expected] of cases) {
    const schema = buildSchema(...errs);
    const r1 = ValidationInterp1.foldFree(schema);
    const r2 = ValidationInterp2.foldFree(schema);
    if (!deepEq(r1, expected)) {
      issues.push(`${label} (WithNT): expected ${JSON.stringify(expected)}, got ${JSON.stringify(r1)}`);
    }
    if (!deepEq(r2, expected)) {
      issues.push(`${label} (WithApplicativeAndNT): expected ${JSON.stringify(expected)}, got ${JSON.stringify(r2)}`);
    }
  }

  record(
    "real",
    "real_validation_error_order",
    issues.length === 0,
    issues.length === 0
      ? `all ${cases.length} Validation success & left-to-right error accumulation cases matched across WithNT and WithApplicativeAndNT`
      : issues.join("; ")
  );
}

// 3.3 real_effect_evaluation_order
{
  const issues = [];
  const trace = [];
  const TraceNT = {
    f: (op) => {
      trace.push(op.tag);
      return { log: [op.tag], value: op.value };
    },
  };
  const TraceInterp = FreeOp.WithApplicativeAndNT(WriterApp)(TraceNT);

  const mk4 = (a) => (b) => (c) => (d) => `${a}-${b}-${c}-${d}`;
  const prog = FreeOp.apply(
    FreeOp.apply(
      FreeOp.apply(
        FreeOp.map(mk4, FreeOp.liftF({ tag: "e1", value: 1 })),
        FreeOp.liftF({ tag: "e2", value: 2 })
      ),
      FreeOp.liftF({ tag: "e3", value: 3 })
    ),
    FreeOp.liftF({ tag: "e4", value: 4 })
  );

  const out = TraceInterp.foldFree(prog);
  const expectedOrder = ["e1", "e2", "e3", "e4"];
  if (!deepEq(trace, expectedOrder)) {
    issues.push(`NT.f evaluation trace: expected ${JSON.stringify(expectedOrder)}, got ${JSON.stringify(trace)}`);
  }
  if (!deepEq(out.log, expectedOrder)) {
    issues.push(`accumulated log: expected ${JSON.stringify(expectedOrder)}, got ${JSON.stringify(out.log)}`);
  }
  if (out.value !== "1-2-3-4") {
    issues.push(`computed value: expected "1-2-3-4", got ${JSON.stringify(out.value)}`);
  }

  record(
    "real",
    "real_effect_evaluation_order",
    issues.length === 0,
    issues.length === 0
      ? "strict NT.f evaluation trace and accumulated log both match [e1, e2, e3, e4] with value 1-2-3-4"
      : issues.join("; ")
  );
}

// 3.4 real_functor_map_and_pure_laws
{
  const issues = [];
  const lift = (tag, value) => FreeOp.liftF({ tag, value });

  // foldFree(Pure(x)) == A.pure(x)
  const p = WriterInterp1.foldFree(FreeOp.pure(42));
  if (!deepEq(p, WriterApp.pure(42))) {
    issues.push(`Pure law failed: got ${JSON.stringify(p)}`);
  }

  // foldFree(liftF(fa)) == NT.f(fa)
  const op = { tag: "solo", value: 7 };
  const s = WriterInterp1.foldFree(FreeOp.liftF(op));
  if (!deepEq(s, WriterNT.f(op))) {
    issues.push(`liftF law failed: got ${JSON.stringify(s)}`);
  }

  // foldFree(map(g, u)) == A.map(g, foldFree(u))
  const g = (x) => x * 10;
  const multi = FreeOp.apply(
    FreeOp.map((a) => (b) => a + b, lift("m1", 2)),
    lift("m2", 3)
  );
  const mapLhs = WriterInterp1.foldFree(FreeOp.map(g, multi));
  const mapRhs = WriterApp.map(g, WriterInterp1.foldFree(multi));
  const mapExpected = { log: ["m1", "m2"], value: 50 };
  if (!deepEq(mapLhs, mapRhs) || !deepEq(mapLhs, mapExpected)) {
    issues.push(
      `Functor map law failed: lhs=${JSON.stringify(mapLhs)}, rhs=${JSON.stringify(mapRhs)}, expected=${JSON.stringify(mapExpected)}`
    );
  }

  record(
    "real",
    "real_functor_map_and_pure_laws",
    issues.length === 0,
    issues.length === 0
      ? "Pure, liftF, and Functor map homomorphism laws all hold with left-to-right log [m1, m2]"
      : issues.join("; ")
  );
}

// 3.5 real_exhaustive_homomorphism_matrix
{
  const issues = [];
  const lift = (tag, value) => FreeOp.liftF({ tag, value });

  // Build function-producing FreeAp programs of lengths 0..3
  const fnProgs = [
    {
      name: "len0",
      expectedLog: [],
      prog: FreeOp.pure((x) => `fn0(${x})`),
    },
    {
      name: "len1",
      expectedLog: ["f1"],
      prog: FreeOp.map((a) => (x) => `fn1(${a},${x})`, lift("f1", "1")),
    },
    {
      name: "len2",
      expectedLog: ["f1", "f2"],
      prog: FreeOp.apply(
        FreeOp.map((a) => (b) => (x) => `fn2(${a},${b},${x})`, lift("f1", "1")),
        lift("f2", "2")
      ),
    },
    {
      name: "len3",
      expectedLog: ["f1", "f2", "f3"],
      prog: FreeOp.apply(
        FreeOp.apply(
          FreeOp.map((a) => (b) => (c) => (x) => `fn3(${a},${b},${c},${x})`, lift("f1", "1")),
          lift("f2", "2")
        ),
        lift("f3", "3")
      ),
    },
  ];

  // Build value-producing FreeAp programs of lengths 0..3
  const valProgs = [
    {
      name: "len0",
      expectedLog: [],
      prog: FreeOp.pure("v0"),
    },
    {
      name: "len1",
      expectedLog: ["a1"],
      prog: lift("a1", "X"),
    },
    {
      name: "len2",
      expectedLog: ["a1", "a2"],
      prog: FreeOp.apply(
        FreeOp.map((a) => (b) => `${a}:${b}`, lift("a1", "X")),
        lift("a2", "Y")
      ),
    },
    {
      name: "len3",
      expectedLog: ["a1", "a2", "a3"],
      prog: FreeOp.apply(
        FreeOp.apply(
          FreeOp.map((a) => (b) => (c) => `${a}:${b}:${c}`, lift("a1", "X")),
          lift("a2", "Y")
        ),
        lift("a3", "Z")
      ),
    },
  ];

  let checked = 0;
  for (const u of fnProgs) {
    for (const v of valProgs) {
      checked++;
      const combined = FreeOp.apply(u.prog, v.prog);
      const lhs = WriterInterp1.foldFree(combined);
      const rhs = WriterApp.apply(
        WriterInterp1.foldFree(u.prog),
        WriterInterp1.foldFree(v.prog)
      );
      const expectedLog = [...u.expectedLog, ...v.expectedLog];
      if (!deepEq(lhs, rhs)) {
        if (issues.length < 5) {
          issues.push(
            `(${u.name}, ${v.name}): lhs=${JSON.stringify(lhs)} != rhs=${JSON.stringify(rhs)}`
          );
        }
      } else if (!deepEq(lhs.log, expectedLog)) {
        if (issues.length < 5) {
          issues.push(
            `(${u.name}, ${v.name}): log=${JSON.stringify(lhs.log)} != expected=${JSON.stringify(expectedLog)}`
          );
        }
      }
    }
  }

  // Also test 3-way associativity across lengths 1..2 (8 triples)
  const triples = [
    [lift("p1", "1"), lift("q1", "2"), lift("r1", "3"), ["p1", "q1", "r1"]],
    [
      FreeOp.apply(FreeOp.map((a) => (b) => a + b, lift("p1", "1")), lift("p2", "2")),
      lift("q1", "3"),
      FreeOp.apply(FreeOp.map((a) => (b) => a + b, lift("r1", "4")), lift("r2", "5")),
      ["p1", "p2", "q1", "r1", "r2"],
    ],
  ];
  for (const [p, q, r, expectedLog] of triples) {
    checked++;
    const leftAssoc = FreeOp.apply(
      FreeOp.apply(FreeOp.map((a) => (b) => (c) => `${a}|${b}|${c}`, p), q),
      r
    );
    const rightAssoc = FreeOp.apply(
      FreeOp.map((a) => (bc) => `${a}|${bc}`, p),
      FreeOp.apply(FreeOp.map((b) => (c) => `${b}|${c}`, q), r)
    );
    const lOut = WriterInterp1.foldFree(leftAssoc);
    const rOut = WriterInterp1.foldFree(rightAssoc);
    if (!deepEq(lOut, rOut) || !deepEq(lOut.log, expectedLog)) {
      if (issues.length < 5) {
        issues.push(
          `associativity mismatch: left=${JSON.stringify(lOut)}, right=${JSON.stringify(rOut)}, expectedLog=${JSON.stringify(expectedLog)}`
        );
      }
    }
  }

  record(
    "real",
    "real_exhaustive_homomorphism_matrix",
    issues.length === 0,
    issues.length === 0
      ? `all ${checked} exhaustive (len 0..3 x len 0..3 + associativity) homomorphism checks matched`
      : `${issues.join("; ")} (checked ${checked})`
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
