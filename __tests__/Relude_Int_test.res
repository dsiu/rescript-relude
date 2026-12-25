open Jest
open Expect

module Int = Relude_Int

describe("Int", () => {
  test("toFloat", () => expect(Int.toFloat(2))->toEqual(2.0))

  test("toFloat (negative)", () => expect(Int.toFloat(-20))->toEqual(-20.0))

  test("fromFloat", () => expect(Int.fromFloat(4.9999))->toEqual(4))

  test("fromFloat (negative)", () => expect(Int.fromFloat(-4.9999))->toEqual(-4))

  test("fromFloat (infinity)", () => expect(Int.fromFloat(infinity))->toEqual(0))

  test("fromFloat (nan)", () => expect(Int.fromFloat(Float.Constants.nan))->toEqual(0))

  test("zero", () => expect(Int.zero)->toEqual(0))

  test("one", () => expect(Int.one)->toEqual(1))

  test("add", () => expect(Int.add(3, 4))->toEqual(7))

  test("subtract", () => expect(Int.subtract(3, 4))->toEqual(-1))

  test("multiply", () => expect(Int.multiply(3, 4))->toEqual(12))

  test("divide", () => expect(Int.divide(13, 4))->toEqual(3))

  test("modulo", () => expect(Int.modulo(13, 4))->toEqual(1))

  test("divideWithModulo", () => expect(Int.divideWithModulo(13, 4))->toEqual((3, 1)))

  test("divideAsFloat", () => expect(Int.divideAsFloat(13, 4))->toEqual(13.0 /. 4.0))

  test("degree", () => expect(Int.degree(42))->toEqual(42))

  test("top", () => expect(Int.top)->toEqual(Js.Int.max))

  test("bottom", () => expect(Int.bottom)->toEqual(Js.Int.min))

  test("rangeAsList for valid range", () =>
    expect(Int.rangeAsList(0, 5))->toEqual(list{0, 1, 2, 3, 4})
  )

  test("rangeAsList for invalid range", () => expect(Int.rangeAsList(5, 0))->toEqual(list{}))

  test("rangeAsArray for valid range", () =>
    expect(Int.rangeAsArray(0, 5))->toEqual([0, 1, 2, 3, 4])
  )

  test("rangeAsArray for invalid range", () => expect(Int.rangeAsArray(5, 0))->toEqual([]))

  test("rangeAsList and rangeAsArray boundary and empty ranges", () =>
    expect((
      Int.rangeAsList(10, 10),
      Int.rangeAsArray(10, 10),
      Int.rangeAsList(Int.bottom, Int.bottom + 3),
      Int.rangeAsArray(Int.bottom, Int.bottom + 3),
      Int.rangeAsList(Int.top - 2, Int.top),
      Int.rangeAsArray(Int.top - 2, Int.top),
      Int.rangeAsList(Int.top, Int.bottom),
      Int.rangeAsArray(Int.top, Int.bottom),
    ))->toEqual((
      list{},
      [],
      list{Int.bottom, Int.bottom + 1, Int.bottom + 2},
      [Int.bottom, Int.bottom + 1, Int.bottom + 2],
      list{Int.top - 2, Int.top - 1},
      [Int.top - 2, Int.top - 1],
      list{},
      [],
    ))
  )

  test("rangeAsList and rangeAsArray large ranges are stack-safe", () => {
    let n = 50000
    let xs = Int.rangeAsList(0, n)
    let arr = Int.rangeAsArray(0, n)
    expect((
      List.length(xs),
      List.head(xs),
      List.head(List.reverse(xs)),
      Array.length(arr),
      arr[0],
      arr[n - 1],
    ))->toEqual((n, Some(0), Some(n - 1), n, Some(0), Some(n - 1)))
  })

  test("add", () => expect(Int.Semiring.add(4, 5))->toEqual(9))

  test("multiply", () => expect(Int.Semiring.multiply(4, 5))->toEqual(20))

  test("subtract", () => expect(Int.Ring.subtract(4, 5))->toEqual(-1))

  test("fromString success", () => expect(Int.fromString("3"))->toEqual(Some(3)))

  test("fromString failure on empty", () => expect(Int.fromString(""))->toEqual(None))

  test("fromString parses leading prefix on mixed (JS parseInt semantics)", () =>
    expect(Int.fromString("3z"))->toEqual(Some(3))
  )

  test("fromString parses leading prefix on float (JS parseInt semantics)", () =>
    expect(Int.fromString("3.14"))->toEqual(Some(3))
  )

  test("fromString failure on alpha", () => expect(Int.fromString("abc"))->toEqual(None))

  testAll(
    "fromString ReScript Stdlib / JS parseInt cases",
    list{
      ("0x1a", Some(26)),
      (" 42 ", Some(42)),
      ("2147483647", Some(2147483647)),
      ("-2147483648", Some(-2147483648)),
      ("2147483648", None),
      ("-2147483649", None),
    },
    ((input, expected)) => expect(Int.fromString(input))->toEqual(expected),
  )

  test("toString", () => expect(Int.toString(1))->toEqual("1"))
})
