open Jest
open Expect
open! Relude.Globals

module Validator = {
  type t<'a> = string => result<'a, string>
}

// The functor we will be using as our metadata type in the FreeAp
module Field = {
  type t<'a> = {
    name: string,
    validator: Validator.t<'a>,
  }

  let make = (name, validator) => {name, validator}

  let map: 'a 'b. ('a => 'b, t<'a>) => t<'b> = (f, {name, validator}) => {
    name,
    validator: \">>"(validator, Result.map(f, _), _),
  }

  module Functor: BsBastet.Interface.FUNCTOR with type t<'a> = t<'a> = {
    type t<'a> = t<'a>
    let map = map
  }
}

// Form is our free-applicative type that we'll use to describe the fields that
// we will support for form building.
module Schema = {
  include Free.Applicative.WithFunctor(Field.Functor)

  // A field is the metadata we capture in the freeap for describing a form
  let field: 'a. (string, Validator.t<'a>) => t<'a> = (name, validator) =>
    liftF(Field.make(name, validator))

  // describes an operation that will parse a string to an int
  let int: string => t<int> = name =>
    field(name, input =>
      Relude.Int.fromString(input)->Result.fromOption(
        "Invalid input for field " ++ (name ++ (" (expected int): " ++ input)),
        _,
      )
    )

  // describes an operation that will parse a string and make sure it's not empty
  let nonEmptyString: string => t<string> = name =>
    field(name, input =>
      Some(input)
      ->Relude.Option.keep(String.isNotEmpty, _)
      ->Relude.Result.fromOption(
        "Invalid input for field " ++ name ++ " (expected non-empty): " ++ input,
        _,
      )
    )
}

module User = {
  type t = {
    first: string,
    last: string,
    age: int,
  }

  let make = first => last => age => {first, last, age}

  // This is our free applicative that describes metadata about a user
  let schema: Schema.t<t> = {
    open Schema.Infix
    make
    ->\"<$>"(Schema.nonEmptyString("first"))
    ->\"<*>"(Schema.nonEmptyString("last"))
    ->\"<*>"(Schema.int("age"))
  }
}

// This is the target applicative into which we will interpret
module ValidationE = Validation.WithErrors(NonEmptyList.SemigroupAny, String)

// This is a demo of how to interpret the DSL into another applicative, like validation.
// The NT thing is pretty nasty, but I couldn't figure out a simpler way to do it.

let validateUser = (first: string, last: string, age: string): ValidationE.t<User.t> => {
  module NT: Relude.Interface.NATURAL_TRANSFORMATION
    with type f<'a> = Field.t<'a>
    and type g<'a> = ValidationE.t<'a> = {
    type f<'a> = Field.t<'a>
    type g<'a> = ValidationE.t<'a>
    let f = (field: f<'a>) =>
      switch field.name {
      | "first" => field.validator(first)->Result.toValidationNel
      | "last" => field.validator(last)->Result.toValidationNel
      | "age" => field.validator(age)->Result.toValidationNel
      | _ => Validation.errorNel("Unexpected field: " ++ field.name)
      }
  }
  module SchemaValidate = Schema.WithApplicativeAndNT(ValidationE.Applicative, NT)
  SchemaValidate.foldFree(User.schema)
}

describe("Relude_Free_Applicative", () => {
  test("validateUser success", () =>
    expect(validateUser("Andy", "White", "101"))->toEqual(
      Validation.VOk({
        open User
        {first: "Andy", last: "White", age: 101}
      }),
    )
  )

  test("validateUser error", () =>
    expect(validateUser("", "", "abc"))->toEqual(
      Validation.VError(
        NonEmpty.List.make(
          "Invalid input for field first (expected non-empty): ",
          list{
            "Invalid input for field last (expected non-empty): ",
            "Invalid input for field age (expected int): abc",
          },
        ),
      ),
    )
  )

  test("foldFree satisfies Applicative homomorphism law", () => {
    let u: Schema.t<int => User.t> = {
      open Schema.Infix
      User.make
      ->\"<$>"(Schema.nonEmptyString("first"))
      ->\"<*>"(Schema.nonEmptyString("last"))
    }
    let v: Schema.t<int> = Schema.int("age")

    module NTErr: Relude.Interface.NATURAL_TRANSFORMATION
      with type f<'a> = Field.t<'a>
      and type g<'a> = ValidationE.t<'a> = {
      type f<'a> = Field.t<'a>
      type g<'a> = ValidationE.t<'a>
      let f = (field: f<'a>) =>
        switch field.name {
        | "first" => field.validator("")->Result.toValidationNel
        | "last" => field.validator("")->Result.toValidationNel
        | "age" => field.validator("abc")->Result.toValidationNel
        | _ => Validation.errorNel("Unexpected field: " ++ field.name)
        }
    }
    module InterpErr = Schema.WithApplicativeAndNT(ValidationE.Applicative, NTErr)
    let errLhs = InterpErr.foldFree(Schema.apply(u, v))
    let errRhs = ValidationE.apply(InterpErr.foldFree(u), InterpErr.foldFree(v))

    module NTOk: Relude.Interface.NATURAL_TRANSFORMATION
      with type f<'a> = Field.t<'a>
      and type g<'a> = ValidationE.t<'a> = {
      type f<'a> = Field.t<'a>
      type g<'a> = ValidationE.t<'a>
      let f = (field: f<'a>) =>
        switch field.name {
        | "first" => field.validator("Andy")->Result.toValidationNel
        | "last" => field.validator("White")->Result.toValidationNel
        | "age" => field.validator("101")->Result.toValidationNel
        | _ => Validation.errorNel("Unexpected field: " ++ field.name)
        }
    }
    module InterpOk = Schema.WithApplicativeAndNT(ValidationE.Applicative, NTOk)
    let okLhs = InterpOk.foldFree(Schema.apply(u, v))
    let okRhs = ValidationE.apply(InterpOk.foldFree(u), InterpOk.foldFree(v))

    expect((errLhs == errRhs, okLhs == okRhs, errLhs))->toEqual((
      true,
      true,
      Validation.VError(
        NonEmpty.List.make(
          "Invalid input for field first (expected non-empty): ",
          list{
            "Invalid input for field last (expected non-empty): ",
            "Invalid input for field age (expected int): abc",
          },
        ),
      ),
    ))
  })

  test("foldFree evaluates effects in left-to-right order", () => {
    let seen = ref(list{})
    module NT: Relude.Interface.NATURAL_TRANSFORMATION
      with type f<'a> = Field.t<'a>
      and type g<'a> = ValidationE.t<'a> = {
      type f<'a> = Field.t<'a>
      type g<'a> = ValidationE.t<'a>
      let f = (field: f<'a>) => {
        seen := list{field.name, ...seen.contents}
        switch field.name {
        | "first" => field.validator("Andy")->Result.toValidationNel
        | "last" => field.validator("White")->Result.toValidationNel
        | "age" => field.validator("101")->Result.toValidationNel
        | _ => Validation.errorNel("Unexpected field: " ++ field.name)
        }
      }
    }
    module SchemaValidate = Schema.WithApplicative(ValidationE.Applicative)
    module Interp = SchemaValidate.WithNT(NT)
    let result = Interp.foldFree(User.schema)

    expect((List.reverse(seen.contents), result))->toEqual((
      list{"first", "last", "age"},
      Validation.VOk({
        open User
        {first: "Andy", last: "White", age: 101}
      }),
    ))
  })

  test("foldFree preserves partial error order and Pure/liftF/map laws", () => {
    module NT: Relude.Interface.NATURAL_TRANSFORMATION
      with type f<'a> = Field.t<'a>
      and type g<'a> = ValidationE.t<'a> = {
      type f<'a> = Field.t<'a>
      type g<'a> = ValidationE.t<'a>
      let f = (field: f<'a>) =>
        switch field.name {
        | "first" => field.validator("")->Result.toValidationNel
        | "last" => field.validator("White")->Result.toValidationNel
        | "age" => field.validator("abc")->Result.toValidationNel
        | _ => Validation.errorNel("Unexpected field: " ++ field.name)
        }
    }
    module Interp = Schema.WithApplicativeAndNT(ValidationE.Applicative, NT)
    let pureLaw = Interp.foldFree(Schema.pure(42)) == ValidationE.pure(42)
    let mappedLhs = Interp.foldFree(Schema.map(u => u.User.first, User.schema))
    let mappedRhs = ValidationE.map(u => u.User.first, Interp.foldFree(User.schema))

    expect((pureLaw, mappedLhs == mappedRhs, validateUser("", "White", "abc")))->toEqual((
      true,
      true,
      Validation.VError(
        NonEmpty.List.make(
          "Invalid input for field first (expected non-empty): ",
          list{"Invalid input for field age (expected int): abc"},
        ),
      ),
    ))
  })
})
