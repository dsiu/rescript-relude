open BsBastet.Interface

@ocaml.text(`
[Relude.Int] contains functions and typeclass instances for the [int] type.
`)
@ocaml.doc("
[toFloat] returns the floating-point representation of the int
")
let toFloat = Float.fromInt

@ocaml.doc("
[fromFloat] turns a float into an int by dropping the fractional part.

Floats that can't be represented as an int (e.g. [infinity], [nan]) will
return 0.
")
let fromFloat = Float.toInt

@ocaml.doc("
The integer value 0
")
let zero = 0

@ocaml.doc("
The integer value 1
")
let one = 1

@ocaml.doc("
Finds the sum of two integers
")
let add: (int, int) => int = \"+"

@ocaml.doc("
Finds the difference of two integers
")
let subtract: (int, int) => int = \"-"

@ocaml.doc("
Finds the product of two integers
")
let multiply: (int, int) => int = \"*"

@ocaml.doc("
Finds the quotient of an integer division
")
let divide: (int, int) => int = \"/"

@ocaml.doc("
Finds the remainder of an integer division
")
let modulo: (int, int) => int = (a, b) => mod(a, b)

@ocaml.doc("
Finds the quotient and remainder of an integer division
")
let divideWithModulo: (int, int) => (int, int) = (a, b) => (divide(a, b), modulo(a, b))

@ocaml.doc("
Converts two int values to floats, then performs a float division
")
let divideAsFloat: (int, int) => float = (a, b) => toFloat(a) /. toFloat(b)

@ocaml.doc("
The top bound (max value) of 32 bit int
")
let top = Int.Constants.maxValue

@ocaml.doc("
The bottom bound (min value) of 32 bit int
")
let bottom = Int.Constants.minValue

@ocaml.doc("
Degree finds the smaller of the absolute value of the given in, or the max int value
")
let degree: int => int = a => Math.Int.min(Math.Int.abs(a), top)

@ocaml.doc("
[rangeAsList(n, m)] returns a list of integers
[[n, n + 1, .. m - 1]].

{[
  rangeAsList(10, 15) == [10, 11, 12, 13, 14];
  rangeAsList(10, 10) == [];
  rangeAsList(15, 10) == [];
]}
")
let rangeAsList = (start: int, end_: int): list<int> =>
  if start >= end_ {
    list{}
  } else {
    let rec go = (acc, current) => {
      let nextAcc = list{current, ...acc}
      if current <= start {
        nextAcc
      } else {
        go(nextAcc, current - 1)
      }
    }
    go(list{}, end_ - 1)
  }

@ocaml.doc("
[rangeAsArray(n, m)] returns an array of integers
[[|n, n + 1, .. m - 1|]].

{[
  rangeAsArray(10, 15) == [|10, 11, 12, 13, 14|];
  rangeAsArray(10, 10) == [||];
  rangeAsArray(15, 10) == [||];
]}
")
let rangeAsArray: (int, int) => array<int> = (start, end_) =>
  if start >= end_ {
    []
  } else {
    Array.fromInitializer(~length=end_ - start, i => start + i)
  }

@ocaml.doc("
[eq(a, b)] returns [true] if the arguments are equal, [false] otherwise.
")
let eq: (int, int) => bool = BsBastet.Int.Eq.eq

module Eq: EQ with type t = int = {
  type t = int
  let eq = eq
}
include Relude_Extensions_Eq.EqExtensions(Eq)

@ocaml.doc("
[Int.compare] returns [`less_than] if the first int is less than the second,
[`greater_than] if the first is larger than the second, and [`equal_to] if the
two ints are the same.

{[
  Int.compare(3, 5) == `less_than;
  Int.compare(3, 3) == `equal_to;
  Int.compare(5, 3) == `greater_than;
]}
")
let compare: (int, int) => ordering = BsBastet.Int.Ord.compare

module Ord: ORD with type t = int = {
  include Eq
  let compare = compare
}
include Relude_Extensions_Ord.OrdExtensions(Ord)

module Bounded: BOUNDED with type t = int = {
  include Ord
  let top = top
  let bottom = bottom
}
include Relude_Extensions_Bounded.BoundedExtensions(Bounded)

module Enum: Relude_Interface.ENUM with type t = int = {
  include Ord
  let pred = i =>
    if i > bottom {
      Some(i - 1)
    } else {
      None
    }
  let succ = i =>
    if i < top {
      Some(i + 1)
    } else {
      None
    }
}
include Relude_Extensions_Enum.EnumExtensions(Enum)

// Not a BoundedEnum b/c cardinality would be larger than an signed int can represent

module Semiring: SEMIRING with type t = int = {
  type t = int
  let zero = zero
  let one = one
  let add = add
  let multiply = multiply
}
include Relude_Extensions_Semiring.SemiringExtensions(Semiring)

module Ring: RING with type t = int = {
  include Semiring
  let subtract = subtract
}
include Relude_Extensions_Ring.RingExtensions(Ring)
include OrdRingExtensions(Ring)

module EuclideanRing: EUCLIDEAN_RING with type t = int = {
  include Ring
  let divide = divide
  let modulo = modulo
  let degree = degree
}

@ocaml.doc("
Map module with an int key
")
module Map = Relude_Map.WithOrd(Ord)

@ocaml.doc("
Set module for ints
")
module Set = Relude_Set.WithOrd(Ord)

@ocaml.doc("
[Int.show] returns the string representation of the provided int.

Note that because there are multiple ways to represent integer constants in
source code, this string representation may not match the exact input to the
function.

{[
  Int.show(57) == \"57\";
  Int.show(0x1a) == \"26\";
]}
")
let show: int => string = Int.toString(_)

@ocaml.doc("
[Int.toString] is an alias for {!val:show}.
")
let toString = show

module Show: SHOW with type t = int = {
  type t = int
  let show = show
}

@ocaml.doc("
[Int.fromString] attempts to parse the given string as an integer. If the given
string is a valid integer, [Some] is returned, otherwise [None].

Note that unlike [parseInt] in JavaScript, this won't return \"the good part\" up
until it fails to parse. If any part of the provided string is not a valid
[int], the whole thing fails to parse and returns [None].

{[
  Int.fromString(\"57\") == Some(57);
  Int.fromString(\"0x1a\") == Some(26);
  Int.fromString(\"57.3\") == None;
  Int.fromString(\"3dozen\") == None;
]}
")
let fromString: string => option<int> = {
  let decimalIntRegex = %re("/^[+-]?[0-9]+$/")
  let hexIntRegex = %re("/^[+-]?0[xX][0-9a-fA-F]+$/")
  let octalIntRegex = %re("/^[+-]?0[oO][0-7]+$/")
  let binaryIntRegex = %re("/^[+-]?0[bB][01]+$/")
  let octalPrefixRegex = %re("/0[oO]/")
  let binaryPrefixRegex = %re("/0[bB]/")

  s =>
    switch RegExp.test(decimalIntRegex, s) {
    | true => Int.fromString(s, ~radix=10)
    | false =>
      switch RegExp.test(hexIntRegex, s) {
      | true => Int.fromString(s, ~radix=16)
      | false =>
        switch RegExp.test(octalIntRegex, s) {
        | true => s->String.replaceRegExp(octalPrefixRegex, "")->Int.fromString(~radix=8)
        | false =>
          switch RegExp.test(binaryIntRegex, s) {
          | true => s->String.replaceRegExp(binaryPrefixRegex, "")->Int.fromString(~radix=2)
          | false => None
          }
        }
      }
    }
}

module Additive = {
  include BsBastet.Int.Additive
}

module Multiplicative = {
  include BsBastet.Int.Multiplicative
}

module Subtractive = {
  include BsBastet.Int.Subtractive
}

module Divisive = {
  include BsBastet.Int.Divisive
}

module Infix = {
  include BsBastet.Int.Infix
  include Relude_Extensions_Eq.EqInfix(Eq)
  include Relude_Extensions_Ord.OrdInfix(Ord)
}
