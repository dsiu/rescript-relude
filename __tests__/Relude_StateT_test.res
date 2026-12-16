open Jest
open Expect

module StateT = Relude.StateT

module State = StateT.State.WithState({
  type t = list<int>
})

let (\"<$>", \"$>", \"<$$>", \"*>", \">>=") = {
  open State.Infix
  (\"<$>", \"$>", \"<$$>", \"*>", \">>=")
}

module Stack = {
  let push: int => StateT.State.t<int, list<int>> = x =>
    StateT.State.modify(xs => list{x, ...xs})->\"$>"(x)

  let pop: StateT.State.t<option<int>, list<int>> = {
    State.get->\">>="(values =>
      switch values {
      | list{} => \"$>"(State.put(list{}), None)
      | list{x, ...xs} => State.put(xs)->\"$>"(Some(x))
      }
    )
  }
}

describe("StateT", () => {
  test("pure", () => {
    let result = State.pure(2)->(State.runStateT(list{}, _))
    expect(result)->toEqual((2, list{}))
  })

  test("put", () => {
    let result =
      State.pure(2)
      ->\">>="(a => State.put(list{a})->\"$>"(a))
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((2, list{2}))
  })

  test("stack example 1 (push)", () => {
    let result =
      Stack.push(1)
      ->\">>="(_ => Stack.push(2))
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((2, list{2, 1}))
  })

  test("stack example 2 (push, pop)", () => {
    let result =
      Stack.push(1)
      ->\">>="(_ => Stack.push(2)->\">>="(_ => Stack.push(3)->\">>="(_ => Stack.pop)))
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((Some(3), list{2, 1}))
  })

  test("stack example 3", () => {
    // do notation :(
    let result =
      Stack.push(1)
      ->\">>="(
        _ =>
          Stack.push(2)->\">>="(
            _ =>
              Stack.push(3)->\">>="(
                _ =>
                  Stack.pop->\">>="(
                    _ => Stack.pop->\">>="(_ => Stack.push(4)->\">>="(_ => Stack.push(5))),
                  ),
              ),
          ),
      )
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((5, list{5, 4, 1}))
  })

  test("stack example 4", () => {
    // do notation :(
    let result =
      Stack.push(1)
      ->\">>="(_ => Stack.push(2))
      ->\">>="(_ => Stack.push(3))
      ->\">>="(_ => Stack.pop)
      ->\">>="(_ => Stack.pop)
      ->\">>="(_ => Stack.push(4))
      ->\">>="(_ => \"<$$>"(Stack.push(5), a => a * 100))
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((500, list{5, 4, 1}))
  })

  test("*> threads state sequentially", () => {
    let result =
      Stack.push(1)
      ->\"*>"(Stack.push(2))
      ->\"*>"(Stack.push(3))
      ->(State.runStateT(list{}, _))
    expect(result)->toEqual((3, list{3, 2, 1}))
  })

  test("apply (<*>, <*, map2) threads state and matches bind", () => {
    let firstRes =
      Stack.push(1)
      ->State.applyFirst(Stack.push(2))
      ->(State.runStateT(list{}, _))
    let map2Res =
      State.map2((a, b) => a * 10 + b, Stack.push(1), Stack.push(2))
      ->(State.runStateT(list{}, _))
    let ff = StateT.State.StateT(xs => (a => a + List.length(xs) * 100, list{9, ...xs}))
    let fa = Stack.push(4)
    let viaApply = State.apply(ff, fa)->(State.runStateT(list{0}, _))
    let viaBind = State.bind(ff, f => State.map(f, fa))->(State.runStateT(list{0}, _))
    expect((firstRes, map2Res, viaApply, viaApply == viaBind))->toEqual((
      (1, list{2, 1}),
      (12, list{2, 1}),
      (104, list{4, 9, 0}),
      true,
    ))
  })

  test("Applicative Interchange and Composition preserve state", () => {
    let u = StateT.State.StateT(xs => (x => x + List.length(xs), list{10, ...xs}))
    let v = StateT.State.StateT(xs => (x => x * (List.length(xs) + 1), list{20, ...xs}))
    let w = StateT.State.StateT(xs => (List.length(xs) + 5, list{30, ...xs}))
    let compose = (f, g, x) => f(g(x))

    let icLhs = State.apply(u, State.pure(42))->(State.runStateT(list{1}, _))
    let icRhs = State.apply(State.pure(f => f(42)), u)->(State.runStateT(list{1}, _))

    let compLhs =
      State.apply(
        State.apply(State.apply(State.pure(f => g => x => compose(f, g, x)), u), v),
        w,
      )->(State.runStateT(list{1}, _))
    let compRhs = State.apply(u, State.apply(v, w))->(State.runStateT(list{1}, _))

    expect((icLhs, icLhs == icRhs, compLhs, compLhs == compRhs))->toEqual((
      (43, list{10, 1}),
      true,
      (25, list{30, 20, 10, 1}),
      true,
    ))
  })

  test("StateT(Option) apply short-circuits when function computation fails", () => {
    module StateOpt = StateT.WithMonad(Relude.Option.Monad)
    let calls = ref(0)
    let failF = StateOpt.StateT(_ => None)
    let trackA = StateOpt.StateT(s => {
      calls := calls.contents + 1
      Some((s * 2, s + 1))
    })
    let resFail = StateOpt.apply(failF, trackA)->(StateOpt.runStateT(10, _))
    let okF = StateOpt.StateT(s => Some((x => x + 1, s + 5)))
    let resOk = StateOpt.apply(okF, trackA)->(StateOpt.runStateT(10, _))
    expect((resFail, calls.contents, resOk))->toEqual((None, 1, Some((31, 16))))
  })
})
