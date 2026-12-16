#!/usr/bin/env node
/**
 * Formal verification suite for Relude_Ior.bind and Relude_Ior.WithThats.Monad.flat_map.
 *
 * Sync commit: f7d615e (fix(ior): preserve and append That values in WithThats.Monad.flat_map)
 * Covers:
 *   - src/Relude_Ior.res:252-267 (bind, flatMap)
 *   - src/Relude_Ior.res:400-416 (WithThats.Monad.flat_map, WithThats.bind)
 *   - src/Relude_Ior.res.mjs (compiled JS output)
 *
 * Zero external npm dependencies (Node built-ins + Z3 CLI + compiled .res.mjs modules).
 * Exit code: 0 if all checks pass, 1 if any check fails.
 */

import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as Ior from "../../src/Relude_Ior.res.mjs";
import * as NonEmpty from "../../src/Relude_NonEmpty.res.mjs";

const startMs = performance.now();
const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);
const repoRoot = path.resolve(__dirname, "../..");
const iorResPath = path.join(repoRoot, "src/Relude_Ior.res");
const iorMjsPath = path.join(repoRoot, "src/Relude_Ior.res.mjs");
const smtPath = path.join(__dirname, "model.smt2");

const results = [];

function record(section, name, passed, detail = "") {
  results.push({ section, name, passed, detail });
  const tag = passed ? "[PASS]" : "[FAIL]";
  console.log(`${tag} ${name}${detail ? ` — ${detail}` : ""}`);
}

function extractTopBindRes(src) {
  const match = src.match(/let bind:[\s\S]*?(?=\n@ocaml\.doc|\nlet flatMap)/);
  return match ? match[0] : null;
}

function extractWithThatsMonadRes(src) {
  const match = src.match(/module Monad:[\s\S]*?(?=\n\s*module Infix)/);
  return match ? match[0] : null;
}

function extractTopBindMjs(src) {
  const match = src.match(/function bind\(fa, f\) \{[\s\S]*?\n\}/);
  return match ? match[0] : null;
}

function extractWithThatsMjs(src) {
  const match = src.match(/function WithThats\(Thats\) \{[\s\S]*?\n\}/);
  return match ? match[0] : null;
}

function deepEqual(a, b) {
  return JSON.stringify(a) === JSON.stringify(b);
}

// ============================================================================
// 1. Code-to-model sync check
// ============================================================================
console.log("=== 1. Code-to-Model Sync Check ===");
{
  const iorRes = fs.readFileSync(iorResPath, "utf8");
  const iorMjs = fs.readFileSync(iorMjsPath, "utf8");
  const syncIssues = [];

  if (typeof Ior.bind !== "function") {
    syncIssues.push("Relude_Ior.bind export is missing or not a function");
  }
  if (typeof Ior.flatMap !== "function") {
    syncIssues.push("Relude_Ior.flatMap export is missing or not a function");
  }
  if (typeof Ior.WithThats !== "function") {
    syncIssues.push("Relude_Ior.WithThats export is missing or not a function");
  }

  const topBindRes = extractTopBindRes(iorRes);
  if (!topBindRes) {
    syncIssues.push("top-level let bind not found in src/Relude_Ior.res");
  } else {
    if (/\|\s*Both\(a,\s*_\)\s*=>\s*f\(a\)/.test(topBindRes)) {
      syncIssues.push(
        "top-level bind (.res) still drops That via `Both(a, _) => f(a)`"
      );
    }
    if (!/Both\(a,\s*b1\)/.test(topBindRes) || !/This\(a2\)\s*=>\s*Both\(a2,\s*b1\)/.test(topBindRes)) {
      syncIssues.push(
        "top-level bind (.res) does not preserve b1 when Both(a, b1) maps to This(a2)"
      );
    }
  }

  const wtMonadRes = extractWithThatsMonadRes(iorRes);
  if (!wtMonadRes) {
    syncIssues.push("WithThats.Monad not found in src/Relude_Ior.res");
  } else {
    if (/let flat_map\s*=\s*bind\b/.test(wtMonadRes)) {
      syncIssues.push(
        "WithThats.Monad (.res) still aliases `let flat_map = bind` without Thats.append"
      );
    }
    if (!/Thats\.append\(b1,\s*b2\)/.test(wtMonadRes)) {
      syncIssues.push(
        "WithThats.Monad.flat_map (.res) does not combine That values via Thats.append(b1, b2)"
      );
    }
  }

  const topBindMjs = extractTopBindMjs(iorMjs);
  if (!topBindMjs) {
    syncIssues.push("function bind not found in src/Relude_Ior.res.mjs");
  } else {
    if (/case "This" :\s*\n\s*case "Both" :/.test(topBindMjs)) {
      syncIssues.push(
        'compiled bind (.res.mjs) still merges "This" and "Both" cases, dropping That'
      );
    }
  }

  const wtMjs = extractWithThatsMjs(iorMjs);
  if (!wtMjs) {
    syncIssues.push("function WithThats not found in src/Relude_Ior.res.mjs");
  } else {
    if (/flat_map:\s*bind\b/.test(wtMjs)) {
      syncIssues.push(
        "compiled WithThats.Monad (.res.mjs) still binds flat_map to top-level bind"
      );
    }
    if (!/Thats\.append/.test(wtMjs)) {
      syncIssues.push(
        "compiled WithThats (.res.mjs) does not call Thats.append"
      );
    }
  }

  record(
    "sync",
    "code_to_model_sync",
    syncIssues.length === 0,
    syncIssues.length === 0
      ? "src/Relude_Ior.{res,res.mjs} top-level bind preserves b1 on This and WithThats.Monad.flat_map preserves/appends via Thats.append"
      : syncIssues.join("; ")
  );
}

// ============================================================================
// 2. Z3 SMT-LIB2 execution
// ============================================================================
console.log("\n=== 2. Z3 SMT-LIB2 Ior Monad Law & Coherence Proofs ===");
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
    with_thats_monad_left_identity:
      "sat — counterexample: flat_map(pure(a), f) != f(a)",
    with_thats_monad_right_identity:
      "sat — counterexample: m = Both(a, b1) yields flat_map(Both(a, b1), pure) = This(a) != Both(a, b1)",
    with_thats_monad_associativity:
      "sat — counterexample: flat_map(flat_map(m, f), g) != flat_map(m, a => flat_map(f(a), g))",
    with_thats_both_semantics:
      "sat — counterexample: Both(a, b1) drops b1 instead of preserving/appending via Thats.append",
    with_thats_monad_apply_coherence:
      "sat — counterexample: ff = Both(f, b1) disagrees between apply(ff, fa) and flat_map(ff, f => map(f, fa))",
    top_level_bind_monad_laws:
      "sat — counterexample: top-level Relude_Ior.bind violates Monad Right Identity on Both(a, b1)",
  };

  const passDetails = {
    with_thats_monad_left_identity:
      "unsat (PROVED: flat_map(pure(a), f) == f(a) for all symbolic a, f)",
    with_thats_monad_right_identity:
      "unsat (PROVED: flat_map(m, pure) == m for all This/That/Both with symbolic payloads)",
    with_thats_monad_associativity:
      "unsat (PROVED: flat_map(flat_map(m, f), g) == flat_map(m, a => flat_map(f(a), g)) under associative non-commutative Semigroup)",
    with_thats_both_semantics:
      "unsat (PROVED: Both(a, b1) -> This(a2)=>Both(a2,b1), That(b2)=>That(b1++b2), Both(a2,b2)=>Both(a2,b1++b2))",
    with_thats_monad_apply_coherence:
      "unsat (PROVED: apply(ff, fa) == flat_map(ff, f => map(f, fa)) on all 7 non-That-collecting pairs)",
    top_level_bind_monad_laws:
      "unsat (PROVED: top-level Relude_Ior.bind satisfies Left Identity, Right Identity, and Associativity)",
  };

  const expectedChecks = [
    "with_thats_monad_left_identity",
    "with_thats_monad_right_identity",
    "with_thats_monad_associativity",
    "with_thats_both_semantics",
    "with_thats_monad_apply_coherence",
    "top_level_bind_monad_laws",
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
// 3. Real-code runtime checks against compiled src/Relude_Ior.res.mjs
// ============================================================================
console.log("\n=== 3. Real-Code Runtime Checks ===");

const ArraySemigroupAny = {
  append: (xs, ys) => xs.concat(ys),
};
const IorArr = Ior.WithThats(ArraySemigroupAny)({});
const IorNEL = Ior.WithThats(NonEmpty.List.SemigroupAny)({});

const nel = (h, ...t) => {
  let list = 0;
  for (let i = t.length - 1; i >= 0; i--) {
    list = { hd: t[i], tl: list };
  }
  return { TAG: "NonEmpty", _0: h, _1: list };
};

// 3.1 real_with_thats_both_matrix (all 9 combinations of input x f(a) for ArraySemigroupAny & NonEmptyList)
{
  const issues = [];

  const cases = [
    {
      name: "This -> This",
      input: Ior.$$this(1),
      fn: (a) => Ior.$$this(a + 10),
      expected: Ior.$$this(11),
    },
    {
      name: "This -> That",
      input: Ior.$$this(1),
      fn: () => Ior.that(["w2"]),
      expected: Ior.that(["w2"]),
    },
    {
      name: "This -> Both",
      input: Ior.$$this(1),
      fn: (a) => Ior.both(a + 10, ["w2"]),
      expected: Ior.both(11, ["w2"]),
    },
    {
      name: "That -> (short-circuit)",
      input: Ior.that(["w1"]),
      fn: (a) => Ior.both(a + 10, ["w2"]),
      expected: Ior.that(["w1"]),
    },
    {
      name: "Both -> This (preserve b1)",
      input: Ior.both(1, ["w1"]),
      fn: (a) => Ior.$$this(a + 10),
      expected: Ior.both(11, ["w1"]),
    },
    {
      name: "Both -> That (append b1 ++ b2)",
      input: Ior.both(1, ["w1"]),
      fn: () => Ior.that(["w2"]),
      expected: Ior.that(["w1", "w2"]),
    },
    {
      name: "Both -> Both (append b1 ++ b2)",
      input: Ior.both(1, ["w1"]),
      fn: (a) => Ior.both(a + 10, ["w2"]),
      expected: Ior.both(11, ["w1", "w2"]),
    },
  ];

  for (const c of cases) {
    const viaBind = IorArr.bind(c.input, c.fn);
    const viaFlatMap = IorArr.flatMap(c.fn, c.input);
    const viaInfix = IorArr.Infix.$great$great$eq(c.input, c.fn);
    if (!deepEqual(viaBind, c.expected)) {
      issues.push(`bind(${c.name}): expected ${JSON.stringify(c.expected)}, got ${JSON.stringify(viaBind)}`);
    }
    if (!deepEqual(viaFlatMap, c.expected)) {
      issues.push(`flatMap(${c.name}): expected ${JSON.stringify(c.expected)}, got ${JSON.stringify(viaFlatMap)}`);
    }
    if (!deepEqual(viaInfix, c.expected)) {
      issues.push(`>>=(${c.name}): expected ${JSON.stringify(c.expected)}, got ${JSON.stringify(viaInfix)}`);
    }
  }

  // Also check NonEmpty.List.SemigroupAny
  const nelRes = IorNEL.bind(Ior.both(1, nel("w1")), (a) => Ior.both(a + 1, nel("w2")));
  const nelExpected = Ior.both(2, nel("w1", "w2"));
  if (!deepEqual(nelRes, nelExpected)) {
    issues.push(`NonEmptyList Both->Both: expected ${JSON.stringify(nelExpected)}, got ${JSON.stringify(nelRes)}`);
  }

  record(
    "real",
    "real_with_thats_both_matrix",
    issues.length === 0,
    issues.length === 0
      ? "all 7 WithThats.{bind,flatMap,>>=} cases + NonEmptyList SemigroupAny match specification"
      : issues.join("; ")
  );
}

// 3.2 real_with_thats_monad_laws (Left Identity, Right Identity, Associativity across 3x3x3 = 27 triples)
{
  const issues = [];
  const fns = [
    { name: "toThis", fn: (a) => Ior.$$this(a + 1) },
    { name: "toThat", fn: (a) => Ior.that([`f:${a}`]) },
    { name: "toBoth", fn: (a) => Ior.both(a * 2, [`f:${a}`]) },
  ];
  const gns = [
    { name: "toThis", fn: (a) => Ior.$$this(a + 100) },
    { name: "toThat", fn: (a) => Ior.that([`g:${a}`]) },
    { name: "toBoth", fn: (a) => Ior.both(a + 5, [`g:${a}`]) },
  ];
  const inputs = [
    { name: "This(3)", val: Ior.$$this(3) },
    { name: "That([w0])", val: Ior.that(["w0"]) },
    { name: "Both(3, [w0])", val: Ior.both(3, ["w0"]) },
  ];

  // Left Identity: bind(pure(a), f) == f(a)
  for (const f of fns) {
    const lhs = IorArr.bind(IorArr.pure(3), f.fn);
    const rhs = f.fn(3);
    if (!deepEqual(lhs, rhs)) {
      issues.push(`leftId(${f.name}): ${JSON.stringify(lhs)} != ${JSON.stringify(rhs)}`);
    }
  }

  // Right Identity: bind(m, pure) == m
  for (const m of inputs) {
    const lhs = IorArr.bind(m.val, IorArr.pure);
    if (!deepEqual(lhs, m.val)) {
      issues.push(`rightId(${m.name}): ${JSON.stringify(lhs)} != ${JSON.stringify(m.val)}`);
    }
  }

  // Associativity: bind(bind(m, f), g) == bind(m, a => bind(f(a), g))
  for (const m of inputs) {
    for (const f of fns) {
      for (const g of gns) {
        const lhs = IorArr.bind(IorArr.bind(m.val, f.fn), g.fn);
        const rhs = IorArr.bind(m.val, (a) => IorArr.bind(f.fn(a), g.fn));
        if (!deepEqual(lhs, rhs)) {
          issues.push(`assoc(${m.name}, ${f.name}, ${g.name}): ${JSON.stringify(lhs)} != ${JSON.stringify(rhs)}`);
        }
      }
    }
  }

  record(
    "real",
    "real_with_thats_monad_laws",
    issues.length === 0,
    issues.length === 0
      ? "Left Identity (3/3), Right Identity (3/3), and Associativity (27/27) all hold for WithThats.Monad"
      : issues.join("; ")
  );
}

// 3.3 real_with_thats_monad_apply_coherence (all 7 non-That-collecting pairs)
{
  const issues = [];
  const add10 = (x) => x + 10;
  const ffs = [
    { name: "This(add10)", val: Ior.$$this(add10), isThat: false },
    { name: "That([w1])", val: Ior.that(["w1"]), isThat: true },
    { name: "Both(add10, [w1])", val: Ior.both(add10, ["w1"]), isThat: false },
  ];
  const fas = [
    { name: "This(5)", val: Ior.$$this(5), hasThat: false },
    { name: "That([w2])", val: Ior.that(["w2"]), hasThat: true },
    { name: "Both(5, [w2])", val: Ior.both(5, ["w2"]), hasThat: true },
  ];

  for (const ff of ffs) {
    for (const fa of fas) {
      if (ff.isThat && fa.hasThat) continue; // apply intentionally collects on (That, That)/(That, Both)
      const viaApply = IorArr.apply(ff.val, fa.val);
      const viaMonad = IorArr.bind(ff.val, (f) => IorArr.map(f, fa.val));
      if (!deepEqual(viaApply, viaMonad)) {
        issues.push(
          `coherence(${ff.name}, ${fa.name}): apply=${JSON.stringify(viaApply)} != bind+map=${JSON.stringify(viaMonad)}`
        );
      }
    }
  }

  record(
    "real",
    "real_with_thats_monad_apply_coherence",
    issues.length === 0,
    issues.length === 0
      ? "all 7/7 non-That-collecting (ff, fa) pairs satisfy apply(ff, fa) == bind(ff, f => map(f, fa))"
      : issues.join("; ")
  );
}

// 3.4 real_top_level_bind_monad_laws (top-level Relude_Ior.bind & flatMap)
{
  const issues = [];
  const inputs = [
    { name: "This(3)", val: Ior.$$this(3) },
    { name: "That(w0)", val: Ior.that("w0") },
    { name: "Both(3, w0)", val: Ior.both(3, "w0") },
  ];
  const fns = [
    { name: "toThis", fn: (a) => Ior.$$this(a + 1) },
    { name: "toThat", fn: (a) => Ior.that(`f:${a}`) },
    { name: "toBoth", fn: (a) => Ior.both(a * 2, `f:${a}`) },
  ];
  const gns = [
    { name: "toThis", fn: (a) => Ior.$$this(a + 100) },
    { name: "toThat", fn: (a) => Ior.that(`g:${a}`) },
    { name: "toBoth", fn: (a) => Ior.both(a + 5, `g:${a}`) },
  ];

  // Right Identity: Ior.bind(m, Ior.pure) == m and Ior.flatMap(Ior.pure, m) == m
  for (const m of inputs) {
    const viaBind = Ior.bind(m.val, Ior.pure);
    const viaFlatMap = Ior.flatMap(Ior.pure, m.val);
    if (!deepEqual(viaBind, m.val)) {
      issues.push(`top rightId bind(${m.name}): ${JSON.stringify(viaBind)} != ${JSON.stringify(m.val)}`);
    }
    if (!deepEqual(viaFlatMap, m.val)) {
      issues.push(`top rightId flatMap(${m.name}): ${JSON.stringify(viaFlatMap)} != ${JSON.stringify(m.val)}`);
    }
  }

  // Associativity (27 triples)
  for (const m of inputs) {
    for (const f of fns) {
      for (const g of gns) {
        const lhs = Ior.bind(Ior.bind(m.val, f.fn), g.fn);
        const rhs = Ior.bind(m.val, (a) => Ior.bind(f.fn(a), g.fn));
        if (!deepEqual(lhs, rhs)) {
          issues.push(`top assoc(${m.name}, ${f.name}, ${g.name}): ${JSON.stringify(lhs)} != ${JSON.stringify(rhs)}`);
        }
      }
    }
  }

  record(
    "real",
    "real_top_level_bind_monad_laws",
    issues.length === 0,
    issues.length === 0
      ? "top-level Relude_Ior.{bind,flatMap} satisfy Right Identity (3/3) and Associativity (27/27)"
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
