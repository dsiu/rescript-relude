open Jest
open Expect

module NonEmptyList = Relude_NonEmpty.List
module Ior = Relude_Ior
open Ior

module That = {
  type t =
    | Unknown
    | Warning(string)
}

module IorT = Ior.WithThats(NonEmptyList.SemigroupAny, That)

describe("Ior", () => {
  test("this", () => expect(Ior.this(5))->toEqual(This(5)))

  test("that", () => expect(Ior.that(5))->toEqual(That(5)))

  test("both", () => expect(Ior.both(5, "Warning"))->toEqual(Both(5, "Warning")))

  testAll(
    "isThis",
    list{(Ior.pure(5), true), (Ior.that("Warning"), false), (Ior.both(5, "Warning"), false)},
    ((actual, expected)) => expect(Ior.isThis(actual))->toEqual(expected),
  )

  testAll(
    "isThat",
    list{(Ior.pure(5), false), (Ior.that("Warning"), true), (Ior.both(5, "Warning"), false)},
    ((actual, expected)) => expect(Ior.isThat(actual))->toEqual(expected),
  )

  testAll(
    "isBoth",
    list{(Ior.pure(5), false), (Ior.that("Warning"), false), (Ior.both(5, "Warning"), true)},
    ((actual, expected)) => expect(Ior.isBoth(actual))->toEqual(expected),
  )

  testAll(
    "getThis",
    list{(Ior.pure(5), Some(5)), (Ior.that("Warning"), None), (Ior.both(5, "Warning"), Some(5))},
    ((actual, expected)) => expect(Ior.getThis(actual))->toEqual(expected),
  )

  testAll(
    "getThat",
    list{
      (Ior.pure(5), None),
      (Ior.that("Warning"), Some("Warning")),
      (Ior.both(5, "Warning"), Some("Warning")),
    },
    ((actual, expected)) => expect(Ior.getThat(actual))->toEqual(expected),
  )

  test("partition", () => {
    let actual = Ior.partition(list{
      Ior.this(1),
      Ior.that("2"),
      Ior.both(3, "4"),
      Ior.that("5"),
      Ior.both(6, "7"),
      Ior.that("8"),
      Ior.this(9),
    })
    let expected = (list{1, 9}, list{"2", "5", "8"}, list{(3, "4"), (6, "7")})
    expect(actual)->toEqual(expected)
  })

  test("catThis", () => {
    let actual = Ior.catThis(list{
      Ior.this(1),
      Ior.that("2"),
      Ior.both(3, "4"),
      Ior.that("5"),
      Ior.both(6, "7"),
      Ior.that("8"),
      Ior.this(9),
    })
    let expected = list{1, 3, 6, 9}
    expect(actual)->toEqual(expected)
  })

  test("catThat", () => {
    let actual = Ior.catThat(list{
      Ior.this(1),
      Ior.that("2"),
      Ior.both(3, "4"),
      Ior.that("5"),
      Ior.both(6, "7"),
      Ior.that("8"),
      Ior.this(9),
    })
    let expected = list{"2", "4", "5", "7", "8"}
    expect(actual)->toEqual(expected)
  })

  testAll(
    "mapThis",
    list{(This(42), This(84)), (That("a"), That("a")), (Both(42, "a"), Both(84, "a"))},
    ((input, expected)) => expect(Ior.mapThis(a => a * 2, input))->toEqual(expected),
  )

  testAll(
    "mapThat",
    list{(This(42), This(42)), (That("a"), That("aa")), (Both(42, "a"), Both(42, "aa"))},
    ((input, expected)) => expect(Ior.mapThat(b => b ++ b, input))->toEqual(expected),
  )

  test("tap This", () => {
    let actual = ref(0)
    let _ = Ior.tap(this => actual := this, _ => actual := -1, (_, _) => actual := -2, This(1))
    expect(actual.contents)->toEqual(1)
  })

  test("tap That", () => {
    let actual = ref(0)
    let _ = Ior.tap(_ => actual := -1, that => actual := that, (_, _) => actual := -2, That(1))
    expect(actual.contents)->toEqual(1)
  })

  test("tap Both", () => {
    let actual = ref(0)
    let _ = Ior.tap(
      _ => actual := -1,
      _ => actual := -2,
      (this, that) => actual := this + that,
      Both(1, 2),
    )
    expect(actual.contents)->toEqual(3)
  })

  testAll("tapThis", list{(This(1), 1), (That("Warning"), 0), (Both(5, "Warning"), 0)}, ((
    ior,
    expected,
  )) => {
    let actual = ref(0)
    let _ = Ior.tapThis(a => actual := a, ior)
    expect(actual.contents)->toEqual(expected)
  })

  testAll("tapThat", list{(This(1), 0), (That(1), 1), (Both(1, 2), 0)}, ((ior, expected)) => {
    let actual = ref(0)
    let _ = Ior.tapThat(a => actual := a, ior)
    expect(actual.contents)->toEqual(expected)
  })

  testAll("tapBoth", list{(This(1), 0), (That(2), 0), (Both(1, 2), 3)}, ((ior, expected)) => {
    let actual = ref(0)
    let _ = Ior.tapBoth((a, e) => actual := a + e, ior)
    expect(actual.contents)->toEqual(expected)
  })

  testAll("tapThisOrBoth", list{(This(1), 1), (That(2), 0), (Both(1, 2), 1)}, ((ior, expected)) => {
    let actual = ref(0)
    let _ = Ior.tapThisOrBoth(a => actual := a, ior)
    expect(actual.contents)->toEqual(expected)
  })

  testAll("tapThatOrBoth", list{(This(1), 0), (That(2), 2), (Both(1, 2), 2)}, ((ior, expected)) => {
    let actual = ref(0)
    let _ = Ior.tapThatOrBoth(a => actual := a, ior)
    expect(actual.contents)->toEqual(expected)
  })

  test("map2 This This", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, This(1), This(2)))->toEqual(This(3))
  )

  test("map2 This That", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, This(1), That("W2")))->toEqual(That("W2"))
  )

  test("map2 This Both", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, This(1), Both(2, "W2")))->toEqual(Both(3, "W2"))
  )

  test("map2 That This", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, That("W1"), This(1)))->toEqual(That("W1"))
  )

  test("map2 That That", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, That("W1"), That("W2")))->toEqual(That("W1W2"))
  )

  test("map2 That Both", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, That("W1"), Both(1, "W2")))->toEqual(That("W1W2"))
  )

  test("map2 Both This", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, Both(1, "W1"), This(2)))->toEqual(Both(3, "W1"))
  )

  test("map2 Both That", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, Both(1, "W1"), That("W2")))->toEqual(That("W1W2"))
  )

  test("map2 Both Both", () =>
    expect(Ior.map2(\"++", (a, b) => a + b, Both(1, "W1"), Both(2, "W2")))->toEqual(Both(3, "W1W2"))
  )

  test("map3 This This This", () =>
    expect(Ior.map3(\"++", (a, b, c) => a + b + c, This(1), This(2), This(3)))->toEqual(This(6))
  )

  test("map4 This This This This", () =>
    expect(
      Ior.map4(\"++", (a, b, c, d) => a + b + c + d, This(1), This(2), This(3), This(4)),
    )->toEqual(This(10))
  )

  test("map5 This This This This This", () =>
    expect(
      Ior.map5(
        \"++",
        (a, b, c, d, f) => a + b + c + d + f,
        This(1),
        This(2),
        This(3),
        This(4),
        This(5),
      ),
    )->toEqual(This(15))
  )

  test("pure", () => expect(Ior.pure(5))->toEqual(This(5)))

  testAll(
    "bind",
    list{
      (Ior.this(1), This(2)),
      (Ior.that("Warning"), That("Warning")),
      (Ior.both(1, "Warning"), Both(2, "Warning")),
    },
    ((ior, expected)) => expect(Ior.bind(ior, a => Ior.this(a + 1)))->toEqual(expected),
  )

  testAll(
    "flatMap",
    list{
      (Ior.this(1), This(2)),
      (Ior.that("Warning"), That("Warning")),
      (Ior.both(1, "Warning"), Both(2, "Warning")),
    },
    ((ior, expected)) => expect(Ior.flatMap(a => Ior.this(a + 1), ior))->toEqual(expected),
  )

  test("bind right identity and associativity", () => {
    let m = Ior.both(3, "W0")
    let f = a => Ior.both(a * 2, "W1")
    let g = a => Ior.this(a + 5)
    let rightId = (
      Ior.bind(Ior.this(3), Ior.pure),
      Ior.bind(Ior.that("W0"), Ior.pure),
      Ior.bind(m, Ior.pure),
    )
    let assocLhs = Ior.bind(Ior.bind(m, f), g)
    let assocRhs = Ior.bind(m, a => Ior.bind(f(a), g))
    expect((rightId, assocLhs))->toEqual(((This(3), That("W0"), Both(3, "W0")), assocRhs))
  })

  testAll("fold", list{(Ior.this(1), 10), (Ior.that("2"), 20), (Ior.both(1, "2"), 30)}, ((
    input,
    expected,
  )) => {
    let actual = Ior.fold(
      a => a * 10,
      b => Int.fromString(b)->Relude.Option.getOrThrow * 10,
      (a, b) => a * 10 + Int.fromString(b)->Relude.Option.getOrThrow * 10,
      input,
    )
    expect(actual)->toEqual(expected)
  })

  testAll(
    "toTuple",
    list{(Ior.this(1), (1, "hi")), (Ior.that("2"), (100, "2")), (Ior.both(1, "2"), (1, "2"))},
    ((input, expected)) => {
      let actual = Ior.toTuple(100, "hi", input)
      expect(actual)->toEqual(expected)
    },
  )

  testAll("merge", list{(Ior.this(1), 1), (Ior.that(2), 2), (Ior.both(1, 2), 3)}, ((
    input,
    expected,
  )) => {
    let actual = Ior.merge((a, b) => a + b, input)
    expect(actual)->toEqual(expected)
  })

  testAll("mergeWith", list{(Ior.this("1"), 1), (Ior.that("2"), 2), (Ior.both("1", "2"), 3)}, ((
    input,
    expected,
  )) => {
    let int_of_string = s => s->Int.fromString->Relude.Option.getOrThrow
    let actual = Ior.mergeWith(int_of_string, int_of_string, (a, b) => a + b, input)
    expect(actual)->toEqual(expected)
  })

  describe("WithThats", () => {
    test(
      "map",
      () =>
        Ior.that(NonEmptyList.pure(That.Unknown))
        ->(IorT.map(a => a + 1, _))
        ->expect
        ->toEqual(That(NonEmptyList.pure(That.Unknown))),
    )

    test(
      "apply",
      () =>
        Ior.that(NonEmptyList.pure(That.Unknown))
        ->(IorT.apply(Ior.this(a => a + 1), _))
        ->expect
        ->toEqual(That(NonEmptyList.pure(That.Unknown))),
    )

    test("bind preserves and appends That values on Both", () => {
      let w1 = NonEmptyList.pure(That.Warning("W1"))
      let w2 = NonEmptyList.pure(That.Warning("W2"))
      let w12 = NonEmptyList.make(That.Warning("W1"), list{That.Warning("W2")})
      let bothToThis = IorT.bind(Ior.both(1, w1), a => Ior.this(a + 10))
      let bothToThat = IorT.bind(Ior.both(1, w1), _ => Ior.that(w2))
      let bothToBoth = IorT.bind(Ior.both(1, w1), a => Ior.both(a + 10, w2))
      let flatMapBoth = IorT.flatMap(a => Ior.both(a + 10, w2), Ior.both(1, w1))
      expect((bothToThis, bothToThat, bothToBoth, flatMapBoth))->toEqual((
        Both(11, w1),
        That(w12),
        Both(11, w12),
        Both(11, w12),
      ))
    })

    test("Monad laws (Left Identity, Right Identity, Associativity)", () => {
      let w0 = NonEmptyList.pure(That.Warning("W0"))
      let w1 = NonEmptyList.pure(That.Warning("W1"))
      let w2 = NonEmptyList.pure(That.Warning("W2"))
      let f = a => Ior.both(a * 2, w1)
      let g = a => Ior.both(a + 5, w2)
      let m = Ior.both(3, w0)
      let leftId = IorT.bind(IorT.pure(3), f)
      let rightId = (
        IorT.bind(Ior.this(3), IorT.pure),
        IorT.bind(Ior.that(w0), IorT.pure),
        IorT.bind(m, IorT.pure),
      )
      let assocLhs = IorT.bind(IorT.bind(m, f), g)
      let assocRhs = IorT.bind(m, a => IorT.bind(f(a), g))
      expect((leftId, rightId, assocLhs))->toEqual((
        f(3),
        (This(3), That(w0), m),
        assocRhs,
      ))
    })

    test("Monad-Apply coherence on Both function values", () => {
      let w1 = NonEmptyList.pure(That.Warning("W1"))
      let w2 = NonEmptyList.pure(That.Warning("W2"))
      let ff = Ior.both(a => a + 10, w1)
      let faThis = Ior.this(5)
      let faThat = Ior.that(w2)
      let faBoth = Ior.both(5, w2)
      let viaApply = (IorT.apply(ff, faThis), IorT.apply(ff, faThat), IorT.apply(ff, faBoth))
      let viaMonad = (
        IorT.bind(ff, fn => IorT.map(fn, faThis)),
        IorT.bind(ff, fn => IorT.map(fn, faThat)),
        IorT.bind(ff, fn => IorT.map(fn, faBoth)),
      )
      expect(viaApply)->toEqual(viaMonad)
    })
  })
})
