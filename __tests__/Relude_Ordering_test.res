open Jest
open Expect

module Ordering = Relude.Ordering
module Int = Relude.Int

describe("Ordering", () => {
  testAll(
    "fromInt",
    list{
      (Int.bottom, #less_than),
      (-42, #less_than),
      (-2, #less_than),
      (-1, #less_than),
      (0, #equal_to),
      (1, #greater_than),
      (2, #greater_than),
      (42, #greater_than),
      (Int.top, #greater_than),
    },
    ((input, expected)) => expect(Ordering.fromInt(input))->toEqual(expected),
  )

  testAll(
    "toInt",
    list{(#less_than, -1), (#equal_to, 0), (#greater_than, 1)},
    ((input, expected)) => expect(Ordering.toInt(input))->toEqual(expected),
  )
})

describe("Ordering BoundedEnum", () => {
  test("cardinality", () => expect(Ordering.BoundedEnum.cardinality)->toEqual(3))

  testAll(
    "fromEnum",
    list{(#less_than, -1), (#equal_to, 0), (#greater_than, 1)},
    ((input, expected)) => expect(Ordering.BoundedEnum.fromEnum(input))->toEqual(expected),
  )

  testAll(
    "toEnum",
    list{
      (Int.bottom, None),
      (-2, None),
      (-1, Some(#less_than)),
      (0, Some(#equal_to)),
      (1, Some(#greater_than)),
      (2, None),
      (Int.top, None),
    },
    ((input, expected)) => expect(Ordering.BoundedEnum.toEnum(input))->toEqual(expected),
  )

  testAll(
    "toEnum(fromEnum(x)) round-trip",
    list{#less_than, #equal_to, #greater_than},
    x => expect(x->Ordering.BoundedEnum.fromEnum->Ordering.BoundedEnum.toEnum)->toEqual(Some(x)),
  )
})
