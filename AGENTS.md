# AGENTS.md - Relude ReScript v12

## Documentation References

**IMPORTANT**: When working with code in this repository, always refer to these official documentation sources:

### ReScript Language Reference
- **ALWAYS USE THIS FOR RESCRIPT CODE**: https://rescript-lang.org/llms/manual/llms.txt
- **LLM Full Documentation**: https://rescript-lang.org/llms/manual/llm-full.txt
- **Language Manual**: https://rescript-lang.org/docs/manual/introduction
- **Use for**:
  - ReScript syntax and language features
  - Standard library APIs
  - Type system details
  - External bindings and interop patterns
  - Best practices and idioms
- Ensure suggestions match this version. Refer to the indexed ReScript manual and LLM documentation.
- When dealing with promises, prefer using `async/await` syntax.
- Never ever use the `Belt` or `Js` modules, these are legacy.
- Always use the `JSON.t` type for json.
- Module with React components do require a signature file (`.resi`) for Vite HMR to work. Only the React components can be exposed from the javascript.

## Development Tools

### ReScript LSP Integration
- **IF the rescript-lsp plugin is installed and available in Claude Code**, use it to structurally analyze, search, and navigate ReScript code
- When available, prefer LSP features for:
  - Document symbols and structure analysis (viewing modules, types, functions)
  - Go to definition and find references
  - Type information and hover documentation
  - Structural navigation within functors and modules
- LSP-based code exploration is more accurate than text-based search for understanding ReScript module structure

## Build & Test Commands
- `yarn clean && yarn build` (or `yarn watch` for dev) - Clean & compile ReScript to JavaScript; verify 0 compiler warnings
- `yarn build` - Compile ReScript to JavaScript
- `yarn clean` - Clean build artifacts
- `yarn test` - Run all tests with Jest
- `yarn test -- --testPathPattern="Relude_Option"` - Run single test file
- `yarn test -- -t "isSome"` - Run tests matching a name pattern

## Code Style
- **Language**: ReScript v12 with ES modules (`.res` files, `.res.mjs` output)
- **Functional style**: Prefer idiomatic functional ReScript using standard library APIs (e.g., `Dict.fromArray` over `Dict.make()` + `Dict.set`, `Stdlib.Ordering` predicates over raw numeric comparisons, tail-recursive helpers or `reduce`/`reduceRight` over imperative loops)
- **Escape hatches**: Avoid `%raw`, `Obj.magic`, custom `external` JS bindings, and mutable `ref`/`for` loops unless strictly necessary for JS interop contracts or a proven hot-path constraint; document why pure ReScript cannot express any retained escape hatch
- **Parent-first hierarchy**: Before changing a specialized/child module (e.g., `Relude_Array`, `Relude_List`, `Relude_Option`, `Relude_Result`), check whether the change belongs in a shared parent module or extension functor (e.g., `src/extensions/Relude_Extensions_*`, `Base`, or `Instances` modules) so all consumers inherit it
- **Delegation over duplication**: Delegate shared implementations and typeclass extensions via `include` and functors rather than copy-pasting definitions; inside parameterized functors, consistently use the functor argument's operations instead of bypassing them with concrete module calls
- **Imports**: Use `open Jest` / `open Expect` in tests; prefer module aliases (`module Option = Relude.Option`)
- **Types**: Use ReScript native types; leverage type inference; use polymorphic variants for enums (e.g., `#equal_to`); parametric types use `t<'a>` syntax; module types are `SCREAMING_SNAKE_CASE`
- **Naming**: camelCase for functions/values, PascalCase for modules/types; suffix test files with `_test.res`
- **Infix operators**: Define as escaped strings (e.g., `let \"<<" = ...`, `let \"<$>" = ...`)
- **Pattern matching**: Prefer exhaustive `switch` over if/else
- **Formatting**: 2-space indent; use pipe-first (`->`) for chaining; labeled args with `~name` syntax; modules include type annotations with `with type` where needed
- **Modules**: Use `include` to compose modules; organize by Base, Instances, Specializations pattern; implement as functors when parameterized
- **Error Handling**: Use `Option`/`Result` types; avoid exceptions; `getOrThrow` only when safe
- **Tests**: Use `describe`/`test` blocks from `@glennsl/rescript-jest`; `testAll` for parameterized tests
- **Dependencies**: `rescript-bastet` for typeclass interfaces (Functor, Monad, etc.)

## Upstream Parity & Verification
- **Upstream API parity**: Preserve exported module shapes, functor signatures, and test suite structure from original Relude; do not add new public helpers or non-upstream test APIs unless explicitly requested
- **Divergence documentation**: Whenever a bug fix or change intentionally diverges from original Relude or the initial port, document it in [DIVERGENCES.md](DIVERGENCES.md) and [audit/relude-function-and-test-differences.md](audit/relude-function-and-test-differences.md) in the same PR (including upstream behavior, new behavior, verification command, and regression tests)
- **Signature checks**: Verify public signatures have not drifted (e.g., `npx rescript-tools doc`) after structural refactors
- **Compiled JS review**: Inspect generated `.res.mjs` output on core module refactors to verify clean exports, inlining, and absence of unintended runtime regressions

## Notes
- Ensure each test has only a single expect statement, using tuples where multiple results need to be tested
- Remember to use conventional commits spec for commit message
- Remember to run `yarn clean && yarn build && yarn test` (verifying 0 compiler warnings and all tests passing) before committing any changes
