# Relude

[![GitHub CI](https://img.shields.io/github/workflow/status/reazen/relude/CI/master)](https://github.com/reazen/relude/actions)
[![npm](https://img.shields.io/npm/v/relude.svg)](https://www.npmjs.com/package/relude)
[![Coveralls](https://img.shields.io/coveralls/github/reazen/relude.svg)](https://coveralls.io/github/reazen/relude)

Relude is a functional programming standard library replacement ("prelude") ported to **ReScript v12** on top of `rescript-bastet`.

Visit the [documentation site](https://reazen.github.io/relude) for upstream API reference.

## ReScript v12 conventions

Relude follows Haskell, PureScript, and Bastet typeclass conventions rather than ReScript `Stdlib` conventions.

- **Data-last argument order.** Most functions take the target collection or container last (`Array.map(f, xs)`, `Array.foldLeft(f, init, xs)`, `Array.foldRight(f, init, xs)`). One exception is `bind(xs, f)`, which is data-first to match Haskell `>>=`.
- **Pipe-first requires `_` placeholders.** ReScript v12 is uncurried by default and uses `->` (pipe-first). Piping into data-last functions requires an explicit `_` placeholder at the last position, such as `xs->Relude_Array.foldLeft(f, init, _)`.
- **Unlabeled arguments.** Core functions and Bastet typeclass instances use unlabeled positional arguments.
- **Currying.** Most collection functions are flat uncurried multi-argument functions (`foldLeft: (('b, 'a) => 'b, 'b, array<'a>) => 'b`). Use trailing `...` to partially apply leading arguments (`Relude_Array.foldLeft(f, init, ...)`). Some module functions and combinators use 2-step staged arrows (`Relude_Option_Instances.foldLeft`, `Relude_Function.compose`).
- **Fold callback order.**
  - `foldLeft` passes `(acc, item) => acc`.
  - `foldRight` passes `(item, acc) => acc`, matching Haskell `foldr` (`f(x1, f(x2, init))`). This differs from ReScript `Stdlib`'s `Array.reduceRight` and `List.reduceReverse`, which pass `(acc, item) => acc`.
- **Numeric string parsing.** `Relude_Int.fromString`, `Relude_Float.fromString`, `Relude_String.toInt`, and `Relude_String.toFloat` delegate directly to ReScript `Stdlib`'s `Int.fromString` and `Float.fromString` to stay close to JavaScript `parseInt` and `parseFloat` semantics (leading numeric prefixes in strings such as `"3z"`, `"3.14"`, and `"3.14a"` parse instead of returning `None`). See [DIVERGENCES.md](DIVERGENCES.md) for details.

For data-first, pipe-first (`->`) utilities that extend ReScript `Stdlib` directly without `_` placeholders, use `rescript-stdlib-fp`.
