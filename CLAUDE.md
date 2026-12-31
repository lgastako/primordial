# CLAUDE.md

Guidance for working in this repository. Claude does most of the day-to-day
maintenance here; John will point out style or design specifics as they come up.

## What this project is

`primordial` is the bootstrap (v0) compiler for a new programming language, written
in Haskell. The long-term goal is a **self-modifying agent written in its own
language**, running in the browser, able to change itself and hot-swap the changes
with zero downtime.

### The language

- **Planned differences from Haskell** are listed in `README.md`: `:` and `::`
  swapped (done), exhaustive `case` required (an error, not a warning), and
  `Result` instead of `Either`.
- **Haskell-like in syntax and foundations**: pure, statically typed, Hindley-Milner
  inference, algebraic data types, pattern matching, records.
- **Exhaustiveness is required for all case analysis**: `case` expressions,
  multi-clause functions and guards. A non-exhaustive match is an error.
  `otherwise` counts as a catch-all.
- **A new constructor must be named where a catch-all would take it in**, when a program
  is compiled as a new version of another one. See "New constructors" below.
- **`Int` is i64.** Arbitrary precision will be a separate `Integer` type, later.
- **Lazy by default.** Type classes: see "Type classes" below.
- **Effects follow Roc's platform model.** Programs are pure, and all effects come
  from the host platform.
- **Content-addressed definitions**, inspired by Unison. Definitions and interfaces
  are identified by hash. This gives versioning and safe hot swapping, and makes an
  interface change produce a new identity instead of silently half-matching.

### The VM and runtime model

The VM is high-level, closer to the JVM than to a raw machine. Programs never deal
with hosts, ports, URLs, credentials or file paths.

- **Named, typed endpoints** are the only way to reach the world, for example
  `PostgreSQLDbEndpoint (Name "CustomerDB")` or `CAS (Name "Artifacts")`. An
  endpoint type is an interface; a name is a logical handle.
- **A binding layer outside the program** maps endpoints to real resources: a CAS
  might be IPFS, a local directory or Redis; a DB endpoint maps to a connection
  string with credentials. The program never sees any of this.
- **Endpoints are resolved dynamically, at runtime.** Resolution returns a
  `Result`, because bindings can be missing, revoked or rebound. Handles should be
  revocable.
- **The resolver is itself a capability.** Code receives a scoped resolver and can
  only pass narrowed versions of it to others. Names must never become ambient
  authority. Rough shape:
  ```haskell
  resolve : Resolver -> Iface t -> Name -> Eff (Result ResolveError t)
  narrow  : Resolver -> NamePattern -> Eff Resolver
  ```
- **There are two kinds of endpoint:**
  - *Derived* endpoints are interfaces implemented in-language from endpoints the
    code already holds. They can never grant more authority than their parts. The
    agent may invent these freely, and that is an explicit sub-goal.
  - *Primitive* endpoints are backed by a host adapter and a real-world binding.
    Creating one expands authority, so it goes through the human-controlled layer.
- **Profiles decide which endpoint types exist at all.** Low-level interfaces (raw
  files, sockets) exist for bootstrapping, but the "blessed" profiles do not expose
  them. Concretely, a profile is the set of host imports a module may link against.

### Compilation target

- **WasmGC.** Use GC structs and arrays, not a hand-written garbage collector.
  Guile Hoot is a useful reference for compiling a functional language this way.
- The emitted WASM is tested under **Node**, since V8 supports WasmGC, so tests run
  from `stack test` without a browser.
- **Write our own binary WASM encoder** with `ByteString` builders. Existing Haskell
  WASM libraries are thin and predate WasmGC, and we need full control over the GC
  type encodings.
- Primitive endpoints become WIT-style host imports. In the browser the host is JS:
  IndexedDB or OPFS for a local CAS, `fetch` to an IPFS gateway, and so on.

### Bootstrapping plan

1. **v0 (this repo):** a Haskell compiler that parses the language, type-checks it,
   emits WasmGC and runs `main` under Node.
2. Rewrite the compiler in the language itself, and compile it once with v0. The
   resulting `.wasm` compiler runs in the browser, and from then on the system is
   self-hosting.
3. The agent loop: the agent proposes a source change, the in-browser compiler
   builds it, it's tested in a sandbox, and the code is hot-swapped. The swap,
   test-gate and rollback machinery lives in a small fixed kernel **outside the
   agent's reach**.

**Milestones toward the first working loop:**

1. **Parser** (done): layout-sensitive parsing, fixity resolution and a
   pretty-printer that round-trips. See "The front end" below.
2. **Type checker** (done: inference, signatures, annotations and exhaustiveness):
   Hindley-Milner inference over the parsed module, then an exhaustiveness pass.
   See "The type checker" below.
3. **Code generation** (done): emit WasmGC and run `main` under Node. See
   "Code generation" below.
4. **Laziness** (done): thunks, forcing and strictness analysis. See "Code generation"
   below.
5. **The chat bot** (done, v0): `examples/chat.prim`, a split-window TUI over an
   abstract LLM endpoint, with `Eff`, endpoints, a host runtime and provider
   adapters. See "Effects and the host" below.

6. **Hot swap** (done, v0): a program compiles a new version of itself, hands over its
   state, and gets control back if the new version fails. See "Hot swapping" below.

7. **Self-modification demo** (done, v0): `/change <what>` in the chat bot has the model
   edit the bot's own source. See "The self-changing chat bot" below.
8. **Changes that last** (done): versions of a program are kept in a content-addressed
   store, and it starts from the latest. See "Keeping versions" below.
9. **Versions run in worker threads** (done), so the kernel can stop one that hangs. See
   "Threads" below.
10. **Programs run in a web page** (done, v0), served by `primordial serve`. See "In a
   browser" below.
11. **Modules** (done): export lists, qualified imports and several files. See "Modules" below.
   The platform's types are abstract, and handlers are a module (git-bug a5e1735).
12. **Type classes** (done): `Eq`, `Ord`, `Show`, `Semigroup`, `deriving`, and `Functor` -> `Pointed` (`pure`) ->
   `Applicative` -> `Monad` (git-bug fa69a2d), and `do` for every monad (6d772a6).

Keeping versions in IndexedDB waits until the page has to work without a server.

**Keeping self-hosting viable.** The compiler will eventually be rewritten in the
language itself. Laziness and (later) typeclasses are fine to rely on, because the
language has them. Avoid building the compiler core on GHC-specific type-level
features (GADTs, type families, heavy `DataKinds`) unless there is a real need, so
the rewrite stays straightforward.

## Build and tooling

- Build with **Stack** and **hpack**. `package.yaml` is the source of truth; never
  edit `primordial.cabal` by hand. It is generated by hpack 0.39.6, so use a
  Stack that bundles it (3.11.1 or newer); an older one ignores `package.yaml`
  and doesn't see new modules.
- Modules are picked up automatically from `src/`, `app/` and `test/`.
- The language is `Haskell2010`, so extensions must be enabled explicitly.
- `ghc-options` include `-Wall` and `-Wmissing-export-lists`, so **every module needs
  an explicit export list**, test modules included. Keep the build warning-free.
- Makefile targets:
  - `make build` builds with `-O2`.
  - `make develop` runs ghcid on `stack ghci`.
  - `make run ARGS=...` runs `bin/primordial`.
  - `make compare` shows which modules a change to `compiler/` changes, and `make seed` replaces the seed; see "The compiler in
    the language itself".
  - `make watch` runs `stack test --fast --file-watch`.
- **The command is `bin/primordial`**, a Node script (`host/cli.mjs`) that needs this directory but not Stack. `app/Main.hs` is only
  `primordial-v0`, which the host runs for comparing (`host/v0.mjs`), so build again after a change to v0.
- **Always commit your work as you complete it**: when a coherent piece is done and
  `stack test` passes, commit it, without waiting to be asked. Don't push unless
  John asks. Keep unrelated changes in separate commits.
- **Install missing tools; don't give up.** If a tool the workflow needs
  (`git-bug`, `stack`, `node`, ...) isn't on `PATH`, install it and carry on
  instead of reporting that you can't. Try `sudo apt-get install`, then a
  prebuilt release binary from GitHub (check `uname -m`; put it in
  `~/.local/bin`), then building from source. Only stop and ask if every route
  is blocked, for example by the network policy, and say which one.
- **Issues are tracked with [git-bug](https://github.com/git-bug/git-bug)**, not
  GitHub Issues (`git bug bug`, `git bug bug new`). git-bug drops lines starting
  with `#` from messages, so use bold text for headings.

## Language extensions

Enable extensions **with per-file pragmas**, never `default-extensions` in
package.yaml; more tooling understands per-file pragmas. Every module starts with
at least:

```haskell
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
```

Add others per file as needed (`LambdaCase`, `DeriveGeneric`, `OverloadedLabels`,
`ScopedTypeVariables`, `TypeApplications`, `DataKinds`, and so on). Sort them, and
align the closing `#-}` as `app/Main.hs` does.

## The prelude: `Primordial.Prelude` (Protolude)

- **Always `import Primordial.Prelude`.** Never import Protolude directly, and never
  use the implicit Prelude.
- Project-wide helpers belong in `Primordial.Prelude`.
- It re-exports `protolude-0.3.5` (the version pinned by the Stackage snapshot) and
  adds `cs`.
- It **hides the kind `Type`**, because the compiler's own syntax trees use that
  name everywhere. Import `Data.Kind (Type)` in the rare module that needs the kind.
- It imports `Data.Generics.Labels ()`, so `#field` lenses work in every module.

### Missing or renamed compared with the standard Prelude

| Prelude                            | Here                                                              |
|------------------------------------|-------------------------------------------------------------------|
| `error`                            | `panic :: HasCallStack => Text -> a` (`error` is not exported)    |
| `id`                               | `identity`                                                        |
| `head :: [a] -> a`                 | `head :: Foldable f => f a -> Maybe a`                            |
| `tail`, `init`, `last`, `(!!)`     | `tailMay`, `initMay`, `lastMay`, `atMay`, plus `*Def` and `*Safe` variants |
| `maximum` / `minimum` on empty     | prefer `maximumMay` / `minimumMay`                                |
| `fromJust`, `read`                 | pattern match, `fromMaybe`, `readMaybe`, `readEither`             |
| `lookup` (on assoc lists)          | not exported; use a `Map` or import `Data.List (lookup)`          |
| `undefined`, `trace*`              | exported, but they raise **warnings**; never commit them          |
| `notImplemented`                   | a warning-raising placeholder, also never committed               |

If you really need a partial function, import it explicitly from
`Protolude.Partial` or `Protolude.Unsafe`. That makes it greppable.

### Generalised functions

- **`map` is `fmap`.** It works on any `Functor`, so `map f (Just x)` is fine.
- **`show :: (Show a, StringConv String b) => a -> b`** returns any string type.
  This is convenient, but it is ambiguous when nothing fixes the result type
  (see below).
- **`putStrLn` and `putStr`** go through a `Print` class over `String`, `Text`,
  `LText`, `ByteString` and `LByteString`. Under `OverloadedStrings`, a call like
  `putStrLn "hi"` is ambiguous. **Prefer `putText`** (and `putErrText`, `putLText`,
  `putByteString`).
- **`print`, `putText`, `throwIO` and `throwTo` are lifted to `MonadIO`.**
- **`sum` and `product` are strict** (`foldl'`).
- **Text-based IO and string functions:** `readFile`, `writeFile`, `appendFile`,
  `getLine`, `getContents`, `interact`, `lines`, `words`, `unlines` and `unwords` all
  use strict `Text`. `getArgs` still returns `[String]`.
- **`die :: Text -> IO a`.**

### String conversion: `cs` and `toS`

There are two polymorphic conversion functions in scope:

- **`cs` is our default.** It is defined in `Primordial.Prelude` as
  `strConv Lenient`. It converts between `String`, `Text`, `LText`, `ByteString`
  and `LByteString` in every direction. When it decodes bytes to text, it
  **replaces invalid UTF-8 with U+FFFD** instead of failing.
- **`toS`** is Protolude's `ConvertText`. It is total, but it deliberately has **no
  conversion between bytes and text**. Don't use it; use `cs`.

Rules:

1. **Use `cs` everywhere, except at untrusted boundaries.**
2. At an untrusted boundary, decode explicitly and handle the failure. Examples are
   source files the compiler reads, network or endpoint payloads, and anything
   user-supplied. Use `decodeUtf8' :: ByteString -> Either UnicodeException Text`,
   or `strConv Strict` from `Protolude.Conv`. This way encoding bugs surface instead
   of turning silently into U+FFFD.
3. **Ambiguity is the main gotcha.** `cs` (`StringConv a b => a -> b`) and `show`
   are polymorphic in both directions. Both sides must be fixed by context:
   ```haskell
   putText (cs bytes)              -- fine: putText fixes Text, bytes fixes the source
   let t = cs (show n)             -- ambiguous: annotate
   let t = cs (show n :: String) :: Text
   let t = show n :: Text          -- better: show already targets any string type
   cs "literal"                    -- ambiguous under OverloadedStrings: just use the literal
   ```
   With `TypeApplications`, the type order is source then target:
   `cs @ByteString @Text b`, and `show @Int @Text n`.
4. Don't write `cs (show x)`. `show` already produces the string type you need.

### Name clashes with Protolude exports

Protolude puts many common names in scope. Several of them collide with names a
compiler naturally wants:

`check`, `link`, `force`, `local`, `sym`, `trans`, `repr`, `cast`, `state`, `get`,
`put`, `ask`, `reader`, `group`, `replace`, `ignore`, `try`, `handle`, `retry`,
`wait`, `first`, `second`, `fold`, `swap`, `zero`, `one`, `bit`, `shift`, `ord`,
`chr`, `option`, `diff`.

A top-level definition with one of these names causes an "ambiguous occurrence"
error at its use sites, and a local binding with one causes a `-Wname-shadowing`
warning. Either pick a different name (`typeCheck`, `linkModule`, `forceThunk`), or
hide the Protolude version in that module:

```haskell
import Primordial.Prelude hiding ( check, link )
```

Prefer renaming for local bindings, and `hiding` when the name is the module's
natural vocabulary.

Protolude also exports **types and record fields** that collide with compiler or
library vocabulary:

- From `Data.Monoid`: `Alt`, `First`, `Last`, `Sum`, `Product`, `Any`, `All`,
  `Dual`, `Endo`, `Ap`. That's why case alternatives are `CaseAlt` in the AST.
- From `GHC.Generics`: `Fixity`, `Associativity`, `Prefix`, `Infix`, `Constructor`,
  `Selector`, `Datatype`, `Meta`. That's why the AST uses `OpFixity` and `Assoc`.
- From `GHC.ExecutionStack`: `Location`, `SrcLoc`, and their fields `sourceLine`,
  `sourceColumn`, `srcLoc`, `objectName`, `functionName`. These clash with
  megaparsec's `SourcePos` fields, so `Primordial.Syntax.Lexer` hides them.
- `try` is `Control.Exception.try`. Modules that use megaparsec need
  `import Primordial.Prelude hiding ( try )`.

When a new type name is ambiguous, check `ghci> :info Name` before choosing a
workaround.

Two other gaps:

- **`fail` is not exported.** Protolude exports the `MonadFail` class without its
  method, so import `Control.Monad.Fail ( fail )` where a parser needs it.
- **Use Protolude's `many`, `some` and `optional`** (from `Alternative`). Don't import
  megaparsec's same-named combinators; they would be ambiguous.

Also note that `first` and `second` are the **Bifunctor** versions, not the Arrow
versions.

### Also in scope

- **mtl:** `State`/`StateT`, `Reader`/`ReaderT`, `Except`/`ExceptT`, `MonadState`,
  `MonadReader`, `MonadError`, `get`, `put`, `gets`, `modify`, `asks`, `local`,
  `throwError`, `catchError`, `lift`, `liftIO`.
- **STM and async:** `STM`, `atomically`, `async`, `wait`, `race`, `concurrently`,
  `MVar`, `Chan`.
- **Exceptions:** `Exception`, `SomeException`, `try`, `catch`, `bracket`,
  `finally`, `evaluate`.
- **Combinators:**
  - `bool :: a -> a -> Bool -> a`
  - `(&)`, `on`, `(<&>)`, `($>)`, `void`, `foreach`, `(<<$>>)`
  - `whenM`, `unlessM`, `ifM`, `guardM`
  - `note :: e -> Maybe a -> Either e a`
  - `hush :: Either e a -> Maybe a`
  - `maybeToRight`, `rightToMaybe`
  - `ordNub`, `sortOn`, `uncons`, `unsnoc`, `applyN`, `pass` (`pure ()`)
- **Types only:**
  - `Map`, `Set`, `Seq`, `IntMap` and `IntSet` are exported **as types only**.
    Their functions need qualified imports.
  - `Text`, `LText`, `ByteString`, `LByteString`, `NonEmpty (:|)`, `Proxy`, `Void`,
    `Generic`, `Typeable`, `Hashable`, `NFData`.

## Imports

- **Use explicit import lists** for every unqualified import other than the prelude.
- **Standard qualified aliases:**

  | Module                                  | Alias    |
  |-----------------------------------------|----------|
  | `Data.Map.Strict`                       | `Map`    |
  | `Data.Set`                              | `Set`    |
  | `Data.Sequence`                         | `Seq`    |
  | `Data.IntMap.Strict`                    | `IntMap` |
  | `Data.Text`                             | `T`      |
  | `Data.Text.Lazy`                        | `LT`     |
  | `Data.ByteString`                       | `BS`     |
  | `Data.ByteString.Lazy`                  | `LBS`    |
  | `Data.ByteString.Builder`               | `BB`     |
  | `Data.Vector`                           | `V`      |
  | `Data.Char`                             | `C`      |
  | `Data.Aeson` (and related modules)      | `JSON`   |
  | `Database.PostgreSQL.Simple`            | `PG`     |

  For anything else, choose a short, obvious alias; John will adjust specifics.

- **Lens:** import `Control.Lens` with an explicit list (`(^.)`, `(.~)`, `(%~)`,
  `(?~)`, `view`, `over`, `set`, `Lens'`, and so on). An open import clashes with
  Protolude over `uncons`, `unsnoc` and `(<&>)`.

## Records and lenses

- **Use generic-lens with `OverloadedLabels` and `#field` access.** Records derive
  `Generic`, which needs `DeriveGeneric` under Haskell2010:
  ```haskell
  {-# LANGUAGE DataKinds         #-}
  {-# LANGUAGE DeriveGeneric     #-}
  {-# LANGUAGE OverloadedLabels  #-}

  data Binding = Binding { name :: Text, arity :: Int }
    deriving (Eq, Generic, Show)

  bump :: Binding -> Binding
  bump b = b & #arity %~ (+ 1)

  label :: Binding -> Text
  label b = b ^. #name
  ```
- `#field` needs the orphan instance from `Data.Generics.Labels`.
  `Primordial.Prelude` imports it, and instances propagate through imports, so
  every module has it.
- For "every X inside this value", use generic-lens's `types`, for example
  `over (types @Span) (const noSpan)`. That's how `stripSpans` works.
- Sum types (like the AST) use positional fields, because record fields on sum
  types are partial (`-Wpartial-fields`). Labels are for single-constructor records.
- Don't write hand-written lenses or `makeLenses` unless there's a specific reason.

## Style

There is no formatter yet; John has a particular style and will flag specifics.
Until then, follow `app/Main.hs`:

- 2-space indentation.
- Leading commas in multi-line lists, records and export/import lists.
- Aligned pragmas, `case` arms and import lists where it helps readability.
- `\case` (with `LambdaCase`) for one-argument dispatch.
- `where` blocks with type signatures on local helpers.
- Top-level type signatures always.
- Prefer `Text` over `String`.
- Prefer total functions and `Either`/`Maybe` over exceptions in pure code.
- Use `panic` only for genuine invariant violations.

## Tests

- **Use hspec, with QuickCheck or Hedgehog for properties.** Tests are discovered by
  tasty-discover (`test/Driver.hs`).
- Put modules under `test/` mirroring `src/`, named `*Spec.hs`. For example,
  `test/Primordial/Syntax/ParserSpec.hs` has module `Primordial.Syntax.ParserSpec`.
- Discovered prefixes:
  - `spec_foo :: Spec` for hspec, via tasty-hspec.
  - `prop_foo :: <Testable>` for QuickCheck, via tasty-quickcheck.
  - `hprop_foo :: Property` for Hedgehog. This needs `hedgehog` and `tasty-hedgehog`
    added to the test dependencies in `package.yaml` the first time it is used.
  - `unit_` and `test_` also work, but prefer the ones above.
- Because of `-Wmissing-export-lists`, **test modules export their discovered
  functions explicitly**, for example `module Primordial.FooSpec ( spec_foo ) where`.
- Run `stack test`, or `make watch` for continuous testing. Tests for emitted WASM
  run the output under Node.
- Non-test helper modules (generators, shared helpers) also live under `test/`. They
  must not define `spec_` or `prop_` functions.
- **Generators are plain `Gen` values used with `forAll`**, not `Arbitrary` instances
  for project types. Those instances would be orphans and trigger `-Worphans`.
- To stress a property, pass tasty options, for example:
  `stack test --test-arguments '-p roundTrip --quickcheck-tests 20000 --quickcheck-max-size 60'`.
- Test output can include non-ASCII text, so run with a UTF-8 locale
  (`LANG=C.UTF-8`) or GHC fails with `commitBuffer: invalid argument`.
- **Keep Haskell source files ASCII.** Write non-ASCII test data as escapes, for
  example `"\54620\44544"`. tasty-discover reads test files using the locale
  encoding and crashes on non-ASCII text under a C locale.
- `tasty-discover` is declared under `build-tools` in `package.yaml`, so Stack
  builds and uses the snapshot's version rather than whatever is on `PATH`.

## The front end (`Primordial.Syntax.*`)

The pipeline is: source text → `Parser` → AST with flat operator sequences →
`Fixity` → `Resolve` (which definition each name stands for) → `Scope` check → type checker
(which infers `Deps.bindingGroups` in order) → exhaustiveness → code generation.
`Primordial.Compile` runs all of it: up to the scope check for the prelude, the libraries that are imported
and each module of the program separately, and then for all together. `Primordial.Join` has made one text of the program's
files before that.

| Module                         | Role                                                                 |
|--------------------------------|----------------------------------------------------------------------|
| `Primordial.Syntax`            | Entry point: `parseProgram :: FilePath -> Text -> Either SyntaxError Module`, `renderSyntaxError` |
| `Primordial.Syntax.AST`        | Syntax trees; every node carries a `Span`; `stripSpans` for comparisons |
| `Primordial.Syntax.Lexer`      | Token parsers, comments, literals, and the layout machinery (`block`) |
| `Primordial.Syntax.Parser`     | The grammar, with a sketch in the module header                      |
| `Primordial.Syntax.Fixity`     | The Haskell 2010 fixity resolution algorithm, including prefix negation |
| `Primordial.Syntax.Resolve`    | Name resolution, imports, and what a module exports                  |
| `Primordial.Syntax.Scope`      | Scope and well-formedness checking: `checkModule builtinScope`, `renderScopeErrors` |
| `Primordial.Syntax.Deps`       | Free variables and binding groups (SCCs) for inference               |
| `Primordial.Syntax.Builtins`   | The built-in types, constructors and values, with their types, in surface syntax |
| `Primordial.Syntax.Pretty`     | Rendering back to source                                             |
| `Primordial.Syntax.Files`      | Which file and line an error is in, for a program of several files   |

`primordial parse FILE` prints a file back fully parenthesised; add `--ast` for the
raw tree. `primordial check FILE` also runs the scope check, the type checker and
the exhaustiveness check (with the language's prelude in scope), and prints `ok` or
the errors; `--types` prints the inferred type of every top-level definition of the
file instead of `ok`, and `--since OLD` compares it with an older version. `primordial build FILE [-o OUT]` compiles to a `.wasm`;
`primordial run FILE --bindings B.json` compiles and runs it under the
JavaScript host, and `primordial serve FILE --bindings B.json` serves it to a browser.
`examples/basics.prim` is a tour of the current syntax, `examples/modules.prim` has two
files, and `examples/chat.prim` is the chat bot.

### Design decisions

- **Layout without virtual braces.** `block` parses items aligned on one column.
  Every token goes through `lexeme`, which rejects tokens that aren't strictly
  right of the current item's column (except the item's first token). A token that
  can't continue an item simply ends it, which gives the effect of Haskell's
  `parse-error(t)` rule for the common cases (`let x = 1 in x`). Explicit
  `{ ; }` are not supported yet.
- **Layout columns count code points**, with tabs advancing to the next multiple
  of 8 (Haskell's rule). The lexer computes positions itself (`posAt` in
  `Lexer`) and doesn't use megaparsec's columns: from 9.7 on, megaparsec counts
  East Asian wide characters as two columns, which broke layout on lines with CJK
  text. Megaparsec's own error messages still show its display columns; that's
  fine for carets.
- **Fixity is resolved after parsing**, so fixity declarations can appear anywhere
  in their scope. Top-level declarations scope over the module, and `let`/`where`
  declarations over their block, including the `let` body. An operator can have
  only one fixity declaration per scope. Undeclared operators are `infixl 9`, also
  if one of the same name elsewhere has a fixity. `Fixity.defaultFixities` has the
  built-ins; the prelude declares those of its own operators.
- **The pretty-printer parenthesises every operator application, negation and
  annotation.** This means printing never depends on fixities. It also guarantees
  `parse . render == id` (up to spans), and `prop_roundTrip` tests exactly that.
  Keep it that way: any printer or parser change has to keep the property passing.
  Run the stress settings above after touching either.
- **Literal escapes** are `\n \t \r \0 \\ \" \'` and `\u{hex}` for any Unicode
  scalar value. These deliberately differ from Haskell's decimal and `\&` escapes,
  which are ambiguous. Integers are decimal or `0x` hex, and one
  that doesn't fit in an `Int` is an error (`Scope`). There are no float literals yet.
- **ASCII only, except in strings, characters and comments** (John's choice, for now). The language can't tell
  which other characters are letters, and names that only look the same could fool someone at the approval
  screen. Whitespace is spaces, tabs and line breaks.
- **`:` and `::` are swapped relative to Haskell.** `:` means "has type", in
  signatures (`f : Int -> Int`) and annotations (`(e : Int)`), and is reserved.
  `::` is the list cons constructor (`x :: xs`, `infixr 5`). Remember this when
  writing test sources; Haskell habits will produce the wrong one.
- **In a case alternative's guard, `->` ends an unparenthesised annotation**, so
  `y | p : Bool -> z` works and a function type there needs parentheses. The
  round-trip property doesn't exercise this (the printer parenthesises
  annotations), so it has its own tests.
- **Names say which module they come from.** The parser makes a plain `Name` or a `Qualified` one
  (`Shapes.area`); `Resolve` turns those that stand for a top-level definition into `Global module
  name`. What stays plain is local, a type variable, or a built-in type or constructor. (Built-in
  values are `Global "Prelude"` after `Resolve`, or `Prelude.ord` could mean a local variable.)
  So later passes can use names as keys of maps without mixing up definitions that are called the
  same. Show them with `unName`, or `writtenName` for those that aren't resolved yet, never as an
  identity.
  - A program without a header is the module `Main`, the prelude is `Prelude`.
  - **A name that both the program and the prelude define is ambiguous**, which is an error where
    it is used, unless the program begins with `import Prelude hiding (f, (<>), T(..))`. `T` hides a
    type and a constructor of that name, `T(..)` the type and all its constructors. `Prelude.f` always
    works, also for what is hidden.
  - Syntax always means the prelude's or the built-in definitions, also if they are hidden: `do`
    uses `Global "Prelude" ">>="` (`bindName`). Only the prelude's `otherwise` is a catch-all.
  - `Resolve` keys what is in scope by the way it is written (`Name "area"`, `Qualified "S" "area"`), and
    so do fixities, so qualified operators need nothing special.
  - `parseProgram` does no resolving, because most tests of the front end use undefined names or no
    prelude. `Scope` only validates (all errors at once, in source order).
- **Built-ins** (`Primordial.Syntax.Builtins`) are what can't be written in the language.
  Programs get them as if the prelude defined them, except for those that start with `prim`,
  which only the prelude can use. The table is written
  once, in surface syntax, and both `Scope.builtinScope` and the type checker are
  derived from it, so they cannot drift apart. `Int`, `Char` and `String` are
  primitive types (`String` is not `[Char]`); `Bool` and the list type (type
  constructor `[]`, constructors `[]` and `::`) are ordinary `data` declarations in
  the table.
- **`==`, `<` and the like are in the table without constraints** (`a -> a -> Bool`), only for modules that are checked
  without a prelude, as in many tests. The prelude's classes replace them. `primEq`, `primLt`, ... are the structural
  comparisons that its instances for `Int`, `Char`, `String` and `Bool` use. They work on any value, so keep them private.
- **Binding groups follow Haskell 2010 section 4.5.1:** references to a binding
  that has a type signature are not dependencies, so such a binding is never
  part of a cycle (and a signed self-recursive function is a non-recursive group).
- **Operators:** symbols starting with `:` are constructors (`::`, `:+`, `:|`).
  `:` alone is not an operator. Identifiers become operators with backticks.
  `(op)` is an operator used as a value.

- **`\case` is `ELamCase` until `Resolve`**, which makes a function with a `case` of it, so only the parser, the printer and fixities know it. The name of its argument
  has a space in it, so it can't hide anything. There is no `\cases`: match a tuple.
- **`do` is a node of its own (`EDo`)**, for every monad. The type checker infers it as a whole (`inferDo`): all statements
  share one `m`, which comes from the expected type if there is one, so that a statement that doesn't fit is reported by
  itself. `Elaborate` then makes applications of the prelude's `>>=` of it (`desugarDo`), so later passes never see it.
  A refutable pattern in a bind becomes a non-exhaustive lambda, so the exhaustiveness check rejects it; it knows such a
  lambda by its span, which is that of the pattern (`isBindLambda`), and says that it was a `<-`.
  **Only the last statement can have a result other than `()`** (`nothingLost`), so a forgotten `Result` is an error.
  Dropping one is written `_ <- e`, also where its type is a variable: `each : Monad m => [a] -> (a -> m b) -> m ()` needs it.

### Modules

`module Shapes (Shape(..), Secret, area, (<+>)) where`. The design is in git-bug afb0c17.

- **The export list is required** (only the program itself needs no header). `Shape(..)` exports the
  constructors, too; `Secret` makes the type abstract. Constructors can't be listed by themselves, and
  a module can't export what it imports.
- **Imports are qualified:** `import Shapes` gives `Shapes.area`, `import Shapes as S` gives `S.area`. A
  list only adds plain names: `import Shapes (area)` gives `area` and still all of `Shapes.`. Only the
  prelude is imported openly, and only it can be imported with `hiding`.
- An alias can stand for one module only, and modules can't import each other in a circle.
- **`Shapes.area` has no spaces around the dot**, and neither has `m.text` (see "Records"); with a space on
  either side it is composition. So `Just.f` is a qualified name. The error says what to do.
- **A module is a file**: `Shapes.prim`, in the directory of the program's file (with that exact case, also
  where the file system ignores it). Names are a single
  word for now. The file holds that module and nothing else.
- **The files are joined into one text** (`Primordial.Join`, `Join.prim`): the program's own file first, so that its
  lines keep their numbers, then the modules by name. That text is the program for everything else:
  the hash of a version, `selfSource`, the approval screen, `/change`. A program of one file is that file,
  unchanged.
  - The joined text compiles by itself, because a module in the text is never looked for in a file. The
    compiler endpoint depends on that. Any file may have several modules like that, if it is the
    program's.
  - `Span`s are positions in the joined text. Only `Files.renderError` turns them into a file and a line
    in it, so all errors have to be rendered with that, and positions inside of messages with
    `showLine`.
  - Headers have to start at the left margin, with the rest of the header indented. The approval screen
    and `merge` in the chat bot find modules by that, without parsing.
- **Some modules come with the compiler**, in `prelude/`: the prelude and the libraries `Bytes`, `Handlers`, `List` (`sort`, `sortOn`), `Map` and `Set`.
  They are never part of the program's text. A library is only compiled with programs that
  need it. A module of a program can't have one of these names, and a file with the name is an error where the
  module is imported, because it would silently not be used. So a new library can break programs that have a module
  of that name.
  - A library is an ordinary module that sees only what the prelude exports. `Handlers` and `Bytes` alone can use what is private there.
  - To add one, list it in `compilerModules` (`AST` and `Syntax.prim`), in `libraries` (`Compile`) and in `prelude/names`, after those that it imports, and
    mention it in the chat bot's `guide`.
- **The program is the first module of the text**, whatever it is called. Its `main` and `resume` count.
- Every program is parsed twice, once to find its imports. This is some tens of milliseconds for the
  chat bot.

### Records

`data Message = Message { role : Role, text : String }`. The design is in git-bug b996aef.

- **Fields aren't names of values.** `text` by itself is never a field, so fields can't clash with anything, and two
  records can have the same one. There are no functions for them: `\m -> m.text`.
- **`m.text` and `m { text = x }` bind tighter than application**, so `f m { text = x }` has one argument. Only types with
  one constructor can have fields, so no access can fail. An update can't change the type of the record.
- Fields come with the constructor: `T(..)` exports both, and no import has to list them.
- **`Resolve` replaces what only needs the declaration**: `Message { ... }` becomes a `PCon`, or applications of the
  constructor. `EField` and `EUpdate` stay, with the constructors in this module's scope that have the fields.
- **The type of the value decides which record it is** (`fieldTypes` in `Infer`). If it isn't known yet, the only
  candidate is taken, and if there are several, that waits (`postpone`) until a type would be
  generalised (`settle`). Until then the types of its fields can't be generalised either.
- **`Typecheck.Elaborate` then makes a `case` of both**, so exhaustiveness and code generation know nothing of records. They
  need the module that `typeCheckModule` returns, not the one that it was given.
- A record is an ordinary constructor in every other way: `Message User "hi"` works, too.

### Type classes

`class Eq a => Ord a where`, `instance Eq a => Eq [a] where`, `f : Eq a => a -> Bool`, `deriving (Eq, Ord, Show)`. The design is
in git-bug fa69a2d.

- **An instance is in the module of the class or of the type**, so there can be only one, and no imports are needed for
  it. It is for a type constructor with a different variable for each parameter (no `Eq [Int]`, no synonyms).
- **Constraints are about variables only**, and only come before the whole type of a signature or annotation
  (`TQual`). A class has one parameter: a type, or a type constructor (`Functor`), as its methods say. So there is
  no way to ask for `Eq (f a)`.
- **The hierarchy is `Functor` (`map`) -> `Pointed` (`pure`) -> `Applicative` (`<*>`) -> `Monad` (`>>=`)**, John's choice: `pure`
  has a class of its own. `mapEff`, `mapOk`, `andThen` and the like are the same things for one type.
- **A definition without parameters and without a signature isn't generalised over a class**, because it is computed once:
  `showAll = map show` has one type. There is no defaulting; a type that nothing decides is an error.
- Classes are among the types in `Resolve`: `Eq(..)` in an export, import or `hiding` list is the class with its methods. The
  methods in an instance are matched by name, whether or not they are in scope.
- `showArg` is `show` for the argument of a constructor, with parentheses if needed (instead of `showsPrec`).
- **Dictionaries** (`Typecheck.Elaborate`). Inference notes in `Evidence`, by module and span, which dictionaries a name
  is used with and which parameters a definition gets; `Elaborate` writes them into the module. An instance is a value of
  a constructor with the superclasses and methods; names with spaces in them (`== of Eq Shape`) can't clash.
  So **no two names with constraints may have the same span.**
  - A method at a known type is a direct call of its function, and a method that is just another function without
    constraints (`(==) = primEq`, `(>>=) = bindEff`) is replaced by that. So comparing `Int`s costs nothing extra; keep such instances in this form.
  - What is wanted is solved in `settle`, when a type is about to be generalised, as with records.
  - Definitions that refer to each other all get the same constraints.
- **`Typecheck.Deriving`** makes the methods as syntax, with spans of their own (negative ends), which `tidySpan` hides in errors.
  The context of a derived instance follows from the types of the fields.
- **`Eff` and `Op` must not get instances, and `Resolver` and `Handle` no `Show`**: they would show tokens.

### Not supported yet

Operator sections, `newtype`, records with several constructors, changing a record's type in an update, instances for `[Int]` and the like, exporting what is imported,
negative literal patterns, `where` on lambdas, explicit braces and
semicolons, and floats.

### Verify with the real toolchain

Always verify with `stack test` on the pinned snapshot (LTS 24, GHC 9.10), not a
different GHC or library set. A first attempt with Ubuntu's GHC 9.4 packages
missed a layout bug caused by a megaparsec version difference. Claude's cloud
workspace can reach Hackage, Stackage and GHC downloads, so Stack works there too.

## The compiler in the language itself (`compiler/`)

Step 2 of the bootstrapping plan: the lexer (git-bug 0c10a44), the parser (23930ea), fixities (591caa3), name
resolution (5090432), the scope check (bc40e00), the type checker (f1591b9) and code generation (1a1e6aa). It is a complete compiler, which compiles itself
to the module that v0 makes of it. The compiler endpoint and the commands use it (git-bug 6b12457); see "Two compilers" below. What it makes counts, and v0 only compares. How
to do without v0, in steps, is in git-bug be4b75b.

- **They have to agree with v0**, so a change to the syntax has to be made in both. The specs in `test/Primordial/SelfHosted/`
  compare the results for all `.prim` files and generated modules, and for the parser also for sources with mistakes in them.
- **They have to work with the stack of a browser**: no recursion for each character, token or item that isn't a tail call or lazy, and
  what is passed along has to be evaluated (`rest` in the lexer). The tests run with 1 MB. Nesting does use the stack: a Chromium worker
  manages 200 parentheses inside each other, but not 400.
- **`Lexer.prim`**: `lex : String -> [Token]`, a lazy list. Unlike in v0, tokens don't depend on the parser: a
  qualified name is one token, and so is `.text` right after another token. Layout is left to the parser. The first
  error is the last token (`Wrong`). The tests compare it with the tokens that the Haskell parser read (`tokenSpans`).
- `Number` can hold the smallest `Int`, which stands for 9223372036854775808. The parser passes it on (`LInt`), as v0's does, and `Scope`
  rejects it where it isn't negated. Larger numbers are an error of the lexer, so they are reported alone, while v0 reports them with the
  program's other errors. That stays until there is an `Integer` (John's choice). Don't let another negative number stand for
  them: negative literals in patterns will need those (git-bug 0973955).
- **`Syntax.prim`** is the tree, with the constructors of `Primordial.Syntax.AST` in the same order and with the same arguments. Keep it so: the
  tests compare v0's tree with what a derived `Show` prints (`test/Primordial/SelfHosted/Shown.hs`).
- **`Parser.prim`**: `parseModules : String -> Result ParseError [Module]`, with flat operator sequences.
  - Peek at the next token and `case` on it (`peek`). Only where that isn't enough, use `attempt` or `orElse`, and never around something
    that can contain itself, or nested input takes exponential time.
  - A token belongs to an item if it is to the right of the item's column, or is its first (`visible`). `peek` doesn't show others.
  - `many`, `separated` and `block` are loops. They are told which tokens begin an item (`beginsPattern` and the like), so
    a new form of pattern, expression or declaration has to be added there, too.
  - Its error messages are its own and aren't compared with v0's.
- **`Pretty.prim`** is a port of `Primordial.Syntax.Pretty`. Tests see how sources were parsed in what it prints (`syntaxWith` in `Own`), and
  `host/compile.mjs DIR syntax FILE` prints a program. Of characters that can't be seen, it only escapes control characters.
- **`Fixity.prim`**: `resolveFixities : Fixities -> Module -> Result FixityError Module`, a port of `Primordial.Syntax.Fixity`. It is given the
  fixities of what the module imports (`Load` does that). Its errors have to be those of v0, word for word.
  Its test has a generator of its own, because generated modules are printed with all parentheses. Right-associative operators use
  the stack for each one in a row: 2,000 work with 1 MB, 5,000 don't.
- **`Builtins.prim`** is a copy of the table in `Primordial.Syntax.Builtins`; `DepsSpec` compares them. **`Deps.prim`** has `components`, in the
  order of Haskell's `Data.Graph`, and what patterns and blocks bind.
- **`Resolve.prim`** is a port of `Primordial.Syntax.Resolve`, and **`Load.prim`** of what `Primordial.Compile` does up to there (`resolveProgram`).
  - `prepare` is given the sources of the prelude and the libraries, because the language can't embed files. `load` then takes the text of a
    program, and gives the resolved modules together with all errors, those of the scope check as well, in the order of the source.
  - Errors are collected on the way (`Resolved`). Lists are resolved with `each`, which is a loop.
  - Exports and scopes are made with `exports` and `inScope`, which evaluate the maps in them. Otherwise they become long chains.
- **`Scope.prim`** is a port of `Primordial.Syntax.Scope`, and **`Errors.prim`** has the errors of both. Lists are checked with `errorsOf`, which is a loop.
  - If a synonym is defined twice and is in a circle, the first definition counts, in both.
- **`Types.prim`** and **`Kinds.prim`** are ports of the modules of the same names in `Primordial.Typecheck`. `Helpers.prim` has loops for
  monads (`each`, `each_`, `foldEach`) and other small things that several passes need.
- **`Unify.prim`** (v0's `Typecheck.Monad`), **`Infer.prim`** and **`Classes.prim`** are the inference (v0's `Typecheck.Infer`), `Deriving.prim` makes the
  methods of derived instances, and **`Typecheck.prim`** runs it all. The monad is a function of an
  environment and a state, and every change of the state evaluates it. What is long (definitions, equations, alternatives) is a loop
  that carries the environment along; only nesting uses the stack.
- **`Elaborate.prim`** has the `Evidence` and `elaborate`. Its result is lazy, so a long `do`, which becomes a deep nesting of lambdas, needs no stack until
  something walks it.
- **`Exhaustive.prim`** and **`NewConstructors.prim`** go through the program with an explicit list of what is left (`Parts.prim`), because a long `do` is a
  deep nesting by then. `Exhaustive` only takes elaborated modules.
- **`Check.prim`** is `checkProgramWith` of v0: from a text to a checked program, or the errors of the first pass that finds any (`Wrong`).
  - **What comes with the compiler is checked once** (`prepare`), each module by itself: the prelude at the start, a library when the first program needs it.
    What is kept of each is a `Part`. v0 checks it all again with every program, on purpose: so the tests that compare them also show that
    checking it apart makes no difference.
  - That works because **every definition in `prelude/` has a signature**, also private ones (a test sees to it). Without them, the order in which a
    program's definitions are inferred could depend on what is in the prelude, and with that the errors.
  - What a part keeps has to be evaluated (`evaluated`, `finished`), or it holds on to the state of the inference.
  - v0 has definitions of the same kind next to each other, of all modules (`assemble` in `Elaborate.prim`). The parts are joined in that order.
  - Definitions of the prelude can replace built-in ones of the same name (`>=`), so what a part defines counts, not only what is new.
  - Getting ready takes some 0.24 s in Node. After that, checking a small program takes a few milliseconds.
  - `SelfHosted/TypecheckSpec` compares types, errors and elaborated modules: of whole programs with the prelude, and of many more with a small prelude of their own (`classes` in `Typed`).
    The numbers in the names of dictionary parameters can differ from v0's, so it numbers them again.
  - `test/Primordial/SelfHosted/Typed.hs` makes expressions for given types, and then exchanges a name or a literal for another. What random programs
    hardly ever have in them is in its `corners`: add to those when a deliberate mistake in the port isn't noticed.
- **`Steps.prim`** is the monad for what comes after that: a state, and functions that say what comes next instead of returning, so nesting only
  needs memory. The one in `Unify` overflows 1 MB at some 2,000 functions inside each other. Results and states are evaluated.
- **`Core.prim`** and **`Desugar.prim`** are ports of the modules of the same names in `Primordial.Codegen`.
- **`Strictness.prim`** also writes into Core what the next pass needs (`mark`): the free variables of each part, and what is certain to be evaluated. v0
  finds that out again at each nested function, which takes quadratic time in a long `do`.
- **`Generate.prim`** is v0's `Codegen.Wasm`, without the runtime library, which is in **`Runtime.prim`**. So the library, the types and `hostBoundary` are there
  twice. `Encode.prim` has no tree of instructions: each is made as its bytes, in a rope.
- **`Files.prim`** and **`Compile.prim`**: `compileProgram : Base -> Files -> Maybe Old -> String -> Result String Bytes`, with errors as v0 renders them, except
  for the messages of the parser. For the types of `main` and `resume`, `hasType` infers only a small definition that uses them, not the whole program again.
- **`Join.prim`** is a port of `Primordial.Join`. It can't read files, so it says which one it needs, with a function that goes on when it is given that.
- **`Endpoint.prim`** has what the host applies, a function from what comes with the compiler, a program and the version before it to the module, its types, its
  syntax or the errors, or to the file that it needs next. The host knows the order of the constructors there (`compile-thread.mjs`).
- **`seed/`** is a compiled compiler, with the prelude that it goes with (git-bug be4b75b). `host/bootstrap.mjs` makes the compiler from it: the seed compiles
  `compiler/` to A, A compiles it to B, and B has to compile it to B again. A test sees to it that this is what v0 makes.
  - Everything uses `madeCompiler` (`host/made.mjs`), which does that when `seed/`, `compiler/` or `prelude/` have changed, in some 10 s, and keeps the
    result in `ignored/compiler/`. So a mistake in `compiler/` shows at the next command, or in the first tests.
  - **Replace the seed only when `compiler/` or `prelude/` is to use something that the seed can't compile**, because each one stays in the history of the
    repository (155 KB). Until then the compiler is written in the language of the seed. So what is new in the language can be used in `compiler/` only after a
    commit that adds it, and then one that replaces the seed (`make seed`); say in the message which commit it was made from.
  - `SelfHosted/SeedSpec` compares the compiler with the seed, without v0: which programs are right, their types, the places of errors, and what programs
    compute (`genRunnable` in `Typed` makes ones that end). `Programs.hs` has the generators for the front end, and `misplaced` in `Typed` those for wrong syntax. Modules and the words of errors may differ. If a deliberate change to the language is noticed
    there, that is another reason to replace the seed.
  - `prelude/names` has the modules that come with the compiler in order, for those that can't ask v0.
  - **`make compare`** (`REV=...`, HEAD by default) shows for which programs in `examples/` and `compiler/` the compiler makes other modules than
    that of the commit did. Use it after changes to `Strictness`, `Desugar`, `Generate` or `Runtime`: a mistake that only makes programs slower, or
    use more memory, is hardly noticed by tests.
- The modules have to be the same as v0's, **byte for byte**. `SelfHosted/CodegenSpec` compares them, and before them Core and the signatures of all functions, to
  show in which pass a difference comes up. `SelfHosted/CompileSpec` compares errors, and has the compiler compile itself.
  - Generating code takes some 0.13 s in Node for a small program, almost all of it for the prelude, 0.2 s for the chat bot and 1 s for the compiler itself (a module of 667 KB).
- The prelude and the chat bot together, 75 KB, take about 60 ms to parse in Node, 50 in Chromium and 125 in Firefox, including the lexer.
- `primordial run compiler/tokens.prim --bindings compiler/bindings.json < FILE` prints the tokens of a file, and `compiler/tree.prim` the tree.

## The type checker (`Primordial.Typecheck.*`)

Runs after the scope check, on the fixity-resolved module. `Primordial.Typecheck`
is the entry point: `typeCheck :: Module -> Either [TypeError] (Map Name Scheme)`, and
`typeCheckModule`, which also returns the module for the passes after it.

| Module                         | Role                                                          |
|--------------------------------|---------------------------------------------------------------|
| `Primordial.Typecheck`         | `typeCheck`, `renderTypeErrors`                               |
| `Primordial.Typecheck.Types`   | `Ty`, `Scheme`, and rendering                                 |
| `Primordial.Typecheck.Monad`   | The inference monad: fresh variables, levels, unification, instantiate/generalise |
| `Primordial.Typecheck.Kinds`   | The kinds of types, type variables and classes               |
| `Primordial.Typecheck.Infer`   | Expressions, patterns, blocks of bindings, data and type declarations |
| `Primordial.Typecheck.Deriving` | The methods of derived instances, as syntax                 |
| `Primordial.Typecheck.Elaborate` | Writes what was found out about records and classes into the module |
| `Primordial.Typecheck.Exhaustive` | The exhaustiveness pass, separate from inference            |

- **Protolude exports `TypeError` and `typeOf`**, so modules using ours write
  `import Primordial.Prelude hiding ( TypeError )`.
- **Level-based generalisation** (as in OCaml), not environment scans. Each
  unification variable has a let-depth level; a binding group is inferred one level
  deeper and the variables still deeper than the enclosing level are quantified.
- **Bindings are inferred in `Deps.bindingGroups` order.** A binding with a
  signature is checked against it (its signature is in scope for the whole block,
  so polymorphic recursion works). Everything is generalised: there is no value
  restriction, because the language is pure.
- **Signature variables are rigid** (`TyRigid`, with a level) while checking the
  binding, which is what stops them being specialised or escaping. Annotations
  `(e : t)` are checked the same way, with `t` implicitly quantified, so
  `(x : a)` is an error unless `x` really is polymorphic. There is no
  ScopedTypeVariables: an inner signature's `a` is a fresh variable.
- **Errors are per binding group.** An error aborts the group; its names then get
  the type `forall a. a`, so one mistake doesn't produce follow-on errors. All
  groups are still checked, and errors come back in source order.
- **Function, list and tuple types are type applications** of `->`, `[]`, `(,)`,
  `(,,)`, ... and `()`, so unification has no special cases for them.
- **Rows of effects** (`Eff {Llm, Console | r} a`; `TyRow` in `Types`). A row is a set of type
  names, and perhaps a variable for the rest. Labels are always names, never variables, so
  unification stays simple. `type Powers = {Tui, Llm}` names a row.
  - **A closed row limits a definition, not its users.** A computation can be used where more
    effects are allowed: where a value is passed on, `openFor` and `openRow` (`Monad`) give closed
    rows a fresh rest. That is only sound in covariant places, so data types record whether they
    are covariant in each parameter (`Infer.covariance`).
  - Arguments are opened only as far as the parameter's type has rows; `if`, `case` and equations
    open just the outermost row; what a `case` takes apart isn't opened at all. Opening more
    would tie the effects of, say, a stream to those of the code that reads it.
  - For the same reason the types of parameters are known before a body is checked, from a
    signature or from the function that a lambda is passed to (`expectParams`).
  - If the effects of a value get mixed up with its user's anyway, a signature with closed rows
    on the function that takes the value fixes it.
- **Kinds** (`Kinds`): types, rows, and functions of them, such as `Eff : row -> type -> type`. The kinds of a declaration's parameters are inferred from it and
  those it refers to, never from how it is used elsewhere: a parameter is a row if it is the rest of a row, or is
  passed on as one. If nothing says so it is a type, so a row that is phantom has to be marked, in braces:
  `data Eff {r} a = ...`. `Eff` and `Op` are the only ones in the prelude that need it. The kind of a variable in a
  signature follows from its places in it, and
  on the classes in its constraints. Contradictions are left to `convert` in `Infer`, which has the messages.
  - **A variable only stands for constructors that take types**, although data types can have other parameters (rows, or
    constructors as in `data Fix f = ...`). Otherwise `m a b` could be `Eff r x` with a row for `a`. `convert` sees to that
    in what is written, and `unify` (`takesType`) in what is inferred; it is all that unification knows of kinds.
  - **`m a` opens the row of what is passed for it**, if `m` isn't known yet (`openFor`). That is what makes `>>=` and
    generic functions like `each : Monad m => [a] -> (a -> m b) -> m ()` combine effects as `bindEff` does.
- **Type constructors can lack arguments** only where a constructor belongs: as a parameter of kind function, in an
  instance, or as what a synonym stands for (`type Program = Eff Powers`). Synonyms need all their own
  parameters and are expanded during conversion. `[]` is the constructor of lists.
- **Types are identified by name and module**, so a program's own `Bool` is not the built-in one that
  `if` needs. Error messages add the module (`Prelude.Bool`, `Main.Bool`) where two types would
  look the same.

### Exhaustiveness (`Primordial.Typecheck.Exhaustive`)

A separate pass, `checkExhaustive :: Name -> Module -> [ExhaustiveError]` (the name
is that of `otherwise`), which
`primordial check` runs only on a module that type checks. It is syntactic (it
reads the data declarations and the patterns, not types) and is the Maranget
pattern-matrix algorithm; an error shows one value that no equation matches.

- It checks `case`, multi-clause functions and lambda patterns. Tuples and lists
  are treated as constructors (`[]`, `::`, `(,)`, ...); literals are an infinite
  type, so they need a catch-all.
- **Guards:** an equation or alternative only covers anything if its guards end in
  `otherwise` (or `True`). There is no attempt to prove that `x < 0` and `x >= 0`
  together cover everything. The error says so.
- A catch-all covers whatever constructors are left.

### New constructors (`Primordial.Typecheck.NewConstructors`)

`build` and `check` take `--since OLD`, the source that a program was made from. If a type has a constructor that it
doesn't have in OLD, a catch-all that takes it in is an error: it has to be named in a case before that. The design is in
git-bug 7868887.

- **Naming it is how to accept it**, so the decision is in the source and on the approval screen, and nothing has to
  be recorded. In the version after that it isn't new any more.
- The compiler endpoint passes the source of the running version (`base` in `compiler.mjs`), so every program that changes
  itself is checked, and can't avoid it. `run` and `serve` don't check edits of FILE.
- It looks at patterns in `case` and equations, also nested ones, in definitions and instances that OLD has, too. New
  definitions were written for the new type. What guards compare isn't seen, nor are the types of the prelude.
- It runs on the module as it was resolved (`checkedSource`), not as it was elaborated, because derived instances don't count.
- OLD only has to parse. If it doesn't, because the language has changed, `build` says so and goes on; `check` stops.

## The language's prelude (`prelude/Prelude.prim`)

Not to be confused with `Primordial.Prelude` (the Haskell one). It is source in the
language itself, which the compiler gets from the host (v0 embeds it), compiled with every program,
as **a module of its own: nothing in a program can change it**. (A program that defines one of
its names has to hide it to use that; see "Design decisions".) Its header lists what it exports, and
helpers stay out of it. **A new name in that list can break programs that define and use the same
name**, also stored versions when they are recompiled; prefer specific names. It holds the booleans, `Maybe`, `Result`, list and string
functions, and the whole platform interface: `Wire`, `Eff`, `Resolver`, `Handle`,
and the typed wrappers for the console, LLM and terminal endpoints. Anything that
*can* be written in the language is written there, also the classes; only what can't (integer and
string primitives) is in `Syntax.Builtins` and `Codegen.Desugar.primTable`.

- `&&` and `||` are ordinary prelude functions, but compiled inline when saturated
  (they become conditionals), and an `otherwise` guard is dropped. That is only an
  optimisation; a user's own short-circuiting function works too.
- **`foldl` evaluates its accumulator** at each step, unlike Haskell's. `seq` (a
  built-in) and `$!` force a value to its outermost constructor.
- **Folds** are values: `data Fold a b = Fold (a -> Fold a b) b`, what to do with the next value
  and the result so far. A fold returns its next self, because the language can't hide the type
  of its state. `makeFold` makes one, `bothFolds`, `mapFold`, `mapFoldInput` and `mapMaybeFold`
  combine them, and `foldList`, `foldStream` and `stepFold` run them. New combinators must take
  their folds apart by pattern matching, so that each step is evaluated and a long fold
  doesn't need a deep stack; `LazinessSpec` tests that.
- Strings are UTF-8 bytes. `unpack`/`pack`, `stringLength`, `showInt`, `splitLines`
  and friends are in the prelude, written over `primStrLen`/`primStrAt`/
  `primStrFromList`/`primStrSlice`/`primStrAppend`.

### Maps and sets (`prelude/Map.prim`, `prelude/Set.prim`)

Weight-balanced trees, written in the language, with nothing built in. The names and arguments are those of Haskell's `Data.Map`, except
that `map` is the prelude's and that sets and maps meet in `Set` (`keysOf`, `toMap`, `restrictKeys`, `withoutKeys`). The design is in git-bug ca5ca9e.

- **Values are evaluated when they are put in**, so counting doesn't build chains, but no value can depend on the map it is in.
- Only `bin` may make a node, because it evaluates everything in it. `==` and `show` go by the contents, not the shape.
- `MapSpec` compares random operations with `Data.Map` and checks the balance. A new function belongs in its `Step`.

### Bytes (`prelude/Bytes.prim`)

Data that isn't text. Strings are always UTF-8, and nothing may make one that isn't, so `Bytes` is abstract, although it is an array of bytes
inside, as a string is. Programs can't send any to the host yet, except as text (`toBase64`).

## Code generation (`Primordial.Codegen.*`, `Primordial.Wasm.Encode`)

`Desugar` turns the checked AST into `Core` (an untyped lazy lambda calculus with
constructors, primitives and fatbar-style pattern matching: `CMatch`/`CGuard`
fail to the second operand of the nearest enclosing `CAlt`). `Wasm` lowers Core to
a WasmGC module, guided by `Strictness`; `Wasm.Encode` is our own binary encoder.

- **Uniform representation:** every value is a `(ref null eq)`. Integers and chars
  are a struct holding an `i64`; strings are `i8` arrays; constructors, tuples and
  booleans are `{tag, fields array}` (tags are declaration order: `False`=0,
  `[]`=0, `::`=1); functions are `{code, env}` closures taking one argument
  (curried). Tail calls use `return_call`/`return_call_ref`, so loops don't grow
  the stack.
- **Thunks** are a mutable `{code, payload}`: the payload is the environment before
  evaluation, null during it (needing it again then is the "a value depends on
  itself" error), and the value afterwards, when the code is null.
- **The evaluation rule:** calling a function or running a thunk returns an
  evaluated value, never a thunk. Locals, constructor fields and arguments may hold
  thunks and go through `force` where the value is needed. In `Codegen.Wasm`, `gen`
  generates code that evaluates and `delay` code that may not. Forcing a local
  writes the value back, and `fcEvaluated` tracks which locals are known to be
  evaluated (use `scoped` around code that may not run).
- **Three things avoid thunks**, and matter for space and stack as well as speed:
  - `Codegen.Strictness` finds the parameters each named function (top-level or
    local) is certain to evaluate, as a greatest fixed point over the program;
    saturated calls evaluate those arguments first. This is what makes
    accumulator loops run in constant space. It relies on Core variables being
    unique in a program.
  - Values and total arithmetic on evaluated operands are never delayed. Division,
    indexing and comparison are excluded, because they can fail or run
    arbitrary code.
  - Arithmetic on operands of unknown state tests at run time whether they are
    evaluated, and only builds a thunk if not (`speculate`), so counters that are
    passed along undemanded don't grow chains.
- **Known limit:** state that is updated but never looked at still accumulates
  thunks when the update isn't arithmetic. Use `seq` or `$!`.
- **The stack:** recursion that isn't in tail position uses the WASM stack. Programs run in a
  worker thread with a 256 MB stack (`STACK_MB` in `host/thread.mjs`), good for some
  millions of calls, whatever `ulimit -s` says; browsers will not allow that (a Chromium worker
  manages some 13,000, about like Node with 1 MB). So the prelude's string functions must not
  recurse once per character; `runMainInStack` tests that. Overflow is reported as a
  runtime error. Tested on Linux only.
- The module has no imports. It exports `init`, `apply`, `get_main`,
  `get_resume` (if defined), and accessors (`con_tag`, `str_at`, ...) so the host can build
  and inspect values. The accessors force, so the host never sees a thunk, but any of
  them can run program code and trap (`Runtime.call` explains traps). A runtime trap
  records its message first (`last_error`).
- The runtime library (apply, structural compare, string helpers, floor
  `div`/`mod`) is hand-assembled in `Codegen.Wasm.runtimeFuncs`; its function
  indices are fixed (`firstUserFn` is the first free one).
- `init` only allocates: top-level functions become closures and everything else a
  thunk, so their order doesn't matter and values can be recursive.
- Structural comparison (`primEq`, `primLt`, ...) is the runtime `cmp`; it forces as it goes and traps on
  functions. Only the prelude's instances use it, for primitive types.

## Effects and the host (`host/`)

- **`Eff` is an ordinary prelude data type** (effects as data), not a builtin:
  `data Eff r a = Done a | Perform (Wire -> Eff r a) String Wire | Fork (String -> Eff r a) (Eff r Wire)`
  (the host knows the order of these), with `pure`, `bindEff` and `perform`. The host runs it with a trampoline (`host/kernel.mjs`):
  perform the request, resume the program with the response. Reading a request forces
  all of it, so nothing unevaluated crosses the boundary. Nothing in the WASM
  module is async, so no JSPI is needed.
- **`Eff r a` says which effects it may have**, as a row of the interfaces whose endpoints it
  uses (see "The type checker"). Using an endpoint is an effect (`consolePrint : Handle Console ->
  String -> Eff {Console} ()`); resolving one, waiting for a task and `narrow` are not (`Eff r`).
  Write wrappers with closed rows. `Stream` has a row as well, because it contains an `Eff`.
  Without `Handlers` a program can't get around the rows; with it, it can (`interpreting`). What enforces
  authority are the handles.
- **`Eff`, `Op`, `Task`, `Resolver` and `Handle` are abstract**, and `perform` and the codecs with tokens in them
  are private. The rule for what the prelude and `Handlers` export: no program may get at the
  request in an `Eff` other than by handling it, or send the host a request that no `Op` of the prelude
  describes. `Wire`, `Codec`, `Iface`, `Artifact` and `LlmReply` are open.
  - **Instances look into abstract types.** So `Eff` and `Op` have none: code that is given an `Eff` could find the token
    in it by comparing it with effects of its own, or by showing it. Remember this for any new type that has something
    to hide.
  - Handles can be compared. That shows nothing to anybody who doesn't hold them already.
- **Operations are typed.** `Op r req res` is the name of an operation with a `Codec` for its
  request and one for its response, and `call : Op r req res -> req -> Eff r (Result OpError res)`
  performs it. Each wrapper in the prelude is made from an `Op` (`consolePrint` from
  `consolePrintOp`), and only decides what to do with an `OpError`. A new operation needs an `Op`
  with a signature: without one its row fits any effects.
  - Codecs work in both directions, although a program only writes requests and reads
    responses, because handlers do the opposite. Build them with
    `objectCodec`, `oneField`, `bothFields`, `listCodec` and `mapCodec`. `EffSpec` tests that every
    `Op` reads back what it writes; add new ones there.
  - The codec of a response looks for `error`, not `call`, because a response can have an error and
    more (`llmNextOp`). `responseCodec`, `answerCodec`, `maybeCodec` and `doneCodec` do that.
  - The state in `selfSwapOp` stays a plain `Wire`: the host reads it apart from the rest and exactly.
  - Only the requests about tasks (`task.*`) are performed without an `Op`.
  - Programs can't make an `Op`, except with `ownOp` (see "Handlers").
- **`Wire`** (`WNull | WBool | WInt | WStr | WList | WObj`) is the JSON-like tree
  that crosses the boundary in both directions, so the host needs no knowledge of
  program types. Its constructor order is fixed (see `host/wire.mjs`); do not reorder
  it in the prelude without changing the host.
- **Endpoints.** `main : Resolver -> Eff r ()`, for any row; the host passes a resolver for every bound
  name. `resolve res llm "Chat"` returns `Result ResolveError (Handle Llm)`, and
  `narrow res "Chat*"` returns a weaker resolver. Interfaces so far: `console`, `llm`,
  `tui`, `compiler`, `self`.
- **Handles are typed by phantom types.** `Handle i` and `Iface i` say which interface they are
  for (`Console`, `Llm`, `Tui`, `Compiler`, `Self`: types without values), and `llm : Iface Llm`
  and the like are the interfaces as values. The types catch mistakes; the tokens are what
  enforces authority, so the host still checks every handle.
- **Capabilities are tokens** (`host/grants.mjs`). A `Resolver`, `Handle` or `Task` holds a
  random token; only the host knows what it stands for, and it checks every request.
  So code can use only what it was given, whatever it makes up, and anything that creates or
  narrows authority has to be an effect. There must be no global that holds a token.
  **Handing over an `Eff` hands over its handles** to code that imports `Handlers`: it can run the `Eff`
  under `handling` and use the handles that its clauses are given. That is why handlers are a module:
  the import shows, also on the approval screen, and profiles can forbid it later.
- **Bindings** (`host/bindings.mjs`) map names to real resources in a JSON file kept
  outside the program: provider, base URL, model, and the *name of an environment
  variable* holding the key (never the key). See `examples/bindings.json`.
- **LLM adapters** (`host/llm/`): `ollama`, `openai` (any OpenAI-compatible base
  URL), `anthropic`, and `fake` (scripted replies, for tests). An llm endpoint has one
  operation, `stream(messages, signal)`, an async iterable of `{ thinking }` and `{ text }`
  pieces. It must throw if the reply was cut off (a limit of tokens, a lost connection), so
  that half a reply is never taken for a whole one.
- **Models in other languages** (`host/llm/process.mjs`; `docs/providers.md` is for those who write one, and
  `examples/provider.py` is one). The provider `process` runs a `command`, in the directory of the bindings file, and exchanges
  lines of JSON with it. The design is in git-bug c8c76d4. **Change `PROTOCOL` with anything that breaks existing providers.**
  - One process for each binding: started by the first request, kept, and started again after it has ended.
  - Only `end` completes a reply. The process ending, or anything on stdout that isn't part of the protocol, fails all
    replies under way.
  - It never gets a token, only the messages. But it has the host's environment, with the API keys.
  - An endpoint can have a `close`, which ends its process. So whatever ends a host has to call `Host.close`; a provider also has to
    exit when its stdin ends, for a host that was killed.
  - Endpoints write to the host's log with `io.log`, which adds their name. While a terminal is drawn on, the last 100 lines
    of each are kept.
- **Streaming** (`host/reply.mjs`, `Stream` in the prelude). `llmStream` starts a reply
  (`llm.stream`) and gives `data Stream r e a = End | Failed e | Next a (Stream r e a) | Wait
  (Eff r (Task (Stream r e a)))`. `Wait` is a task, so `awaitAny` can wait for keys as well; it runs
  `llm.next`, which returns everything that has arrived since the last time, so a slow
  program gets fewer and longer pieces. Read a stream only once. Cancelling the task that waits
  for it, or `stopStream`, stops the HTTP request. A failure comes last, after all that arrived
  before it. `llmComplete` is for programs that only want the whole text.
- **A stream belongs to the version of the program that opened it** (its token is in that
  version's grants) and can't be handed over in a swap. It goes on arriving during a trial;
  confirming stops it, and after a rollback the old version reads on.
- **Terminals** (`host/tui/`): the program sends a widget tree (`Lines`,
  `StyledLines` (plain or dim), `Input`, `Rule`, `Status`, `Column`) and reads events (`Key`, `Resize`, `Closed`).
  `layout.mjs` is the device-independent part; `headless.mjs` records frames and plays
  a script (tests, no terminal); `ansi.mjs` drives a real terminal directly with
  escape sequences (raw mode, alternate screen, diffing renderer, `keys.mjs` input
  decoder) with no TUI library.
- **Entry points are type checked** by `compileProgram` (`run`, and `build --program`):
  `main : Resolver -> Eff r ()`, and `resume : Resolver -> Wire -> Eff r ()` if there is a
  definition of that name. Plain `build` (`compileModule`) accepts any `main`.
- **Tasks (concurrency).** A request can be started in the background and collected
  later: `spawn : Op r req res -> req -> Eff r (Task (Result OpError res))`, `awaitAny : [Task a] -> Eff r (Maybe a)`
  (the first to finish, which it consumes; the rest keep running, so a lost race drops
  nothing) and `cancelTask`. `mapTask` lets differently typed tasks share one sum type,
  as `chat.prim` does (`Msg = Ev Event | Reply ...`). Typed wrappers exist as
  `tuiNextEventTask` and `llmCompleteTask`. The host side is `Host.spawn/awaitAny/cancel`
  in `host/bindings.mjs`: each task has an `AbortController`, passed to the adapters
  (so cancelling aborts the HTTP request) and to `tui.nextEvent`. A terminal supports
  one waiting `nextEvent` at a time, so keep a single key task and respawn it as it is
  consumed. Nothing is parallel inside WASM: the host interleaves
  requests, the program is still one sequential `Eff`.
- **Forks** are tasks that run a whole `Eff`: `forkTask : Codec a -> Eff r a -> Eff r (Task (Result
  OpError a))`. The program's thread (`evaluate.mjs`) keeps a suspended computation for each, and the
  kernel (`kernel.mjs`) drives them all, one step at a time, in the order in which their responses
  arrive. So a fork that waits holds up nothing, but one that computes for long does.
  - Forks may start tasks and forks. Cancelling one also cancels the request it waits for and
    everything it started that nobody has collected (`parent` in `bindings.mjs`); whoever
    collects its result takes over what it started.
  - A trap in a fork ends the version, or rolls it back on trial, like any other. The time limit
    of a trial and Ctrl-C apply to its steps as well. Forks end when `main` does.
  - A result stays in the thread until it is collected, so it is passed on exactly and lazily.
  - From a swap request on, the old version's forks are not computed: the approval screen relies on
    nothing else drawing. The requests they have made go on, also a waiting `tuiNextEvent`, which
    then takes keys from the new version. They carry on after a rollback, and are
    cancelled when the new version confirms. A state with a fork in it is refused.
  - A fork can't swap, confirm or decline.
- **Handlers** (`prelude/Handlers.prim`, `import Handlers (...)`) carry out operations in the program itself: `handling : [Clause r] -> Eff r a -> Eff r a`,
  with clauses made by `on : Op s req res -> (req -> Eff r (Result OpError res)) -> Clause r`. See
  `examples/handlers.prim`.
  - What a clause does isn't handled by the same handler, so it passes an operation on with `call`.
  - **They must not freeze the program.** So an operation that is started as a task becomes a fork
    when it is handled, with what that means for swaps. The body of a fork is handled, too.
    Unhandled tasks stay requests to the host.
  - `handling` keeps the row. `interpreting` can leave effects out, but nothing checks that the clauses
    cover them; `implementConsole` and `implementLlm` do, for all operations of the interface.
    **An operation that is added to one of these interfaces has to be added there as well.**
  - Clauses are for an operation, not a handle. The request has the handle in it, so a clause can tell
    them apart (with `==`), and a program can make handles for endpoints of its own with `ownHandle` (and
    give them names by handling `resolveOp`). `llmNextOp` has only the token of a reply.
  - `ownOp` makes operations that only handlers know. Both put `own.` in front of the name, so they are
    never taken for one of the host's, and the host refuses them.
  - Clauses have no state from one operation to the next.
- The host runs under Node 22+ (24 is installed here; WasmGC and tail calls are needed).
- **The host is split by platform**, so that it can also run in a browser (git-bug b80f3f9).
  `bindings.mjs` (the `Host`), `kernel.mjs`, `program.mjs`, `evaluate.mjs` and everything they
  import must not need Node; `portable.test.mjs` checks that. What depends on Node goes in the
  platform that a `Host` is given (`node.mjs` or `browser/platform.mjs`: endpoint makers,
  version directory, threads, log).

### Hot swapping (`host/kernel.mjs`, `host/compiler.mjs`)

`examples/swap.prim` is a complete small example.

- `compileSource` (interface `compiler`) turns source into an `Artifact`, named by a
  SHA-256 that covers both the source and the module, or a `CompileError`. See "Two compilers".
- `selfSwap self artifact state` (interface `self`) starts the new version at `resume`, in a
  WASM instance and with grants of its own. The state is a `Wire`, copied exactly. **It returns only if the swap failed**, with the reason.
- **Trial and rollback.** The old version stays suspended in its `selfSwap` request until
  the new one calls `selfConfirm`. If the new one traps, hangs, calls `selfDecline` or ends
  first, the old one resumes. Confirm as late as is practical: after it, a crash ends
  the program. A version on trial can't itself swap.
- **Tasks outlive versions.** Hand over the ones still running with `taskToWire` and
  `taskFromWire` (which is told the `Op`, and can't check it), in particular a waiting
  `tuiNextEventTask`, since a terminal supports only one. A rollback returns the tasks the trial consumed or cancelled. Handles
  don't carry over; resolve them again.
- **Approval belongs to the kernel** (`host/approve.mjs`), so that no change to a program
  can take the question away. A `self` binding must state `approve`: the name of a
  terminal endpoint to ask on, or `false` for nobody. The kernel takes the terminal
  over (`takeOver`), shows a diff of the source, and accepts Ctrl-Y only once all of it
  has been on the screen. Invisible and text-reordering characters are spelled out. Each change is
  shown with the header of the module it is in. Keep
  those properties; the screen is only worth something if it can't be fooled. The new
  version runs nothing before the answer.
- **`self` is the most powerful endpoint**: whoever holds it can install code that gets
  the full resolver. Never pass it to code that isn't trusted.
- **Limits:** effects performed during a trial are not undone.

### Two compilers (`host/compiling.mjs`, `host/compiler.mjs`)

The compiler endpoint has v0 (`primordial-v0 build --program`, or the binding's `command`; `host/v0.mjs`, which also knows
`PRIMORDIAL_V0`) and the compiler in the language itself. The design is in git-bug 6b12457.

- The binding's `"with"` says which to use. **`"both"`** is the default: both compile everything, and **what the one in
  the language makes counts** (since 2026-12-30), also its errors; v0 only compares. If v0 makes other bytes, or only one of them finds errors, the log says so and the program is kept in
  `primordial-disagreement-*` in the temporary directory. That is always a mistake in primordial. The words of errors aren't compared.
  If v0 could not do its work, the log says that nothing was compared, and the program is used all the same, so a page can compile without the server.
  `"own"` is only the one in the language, which is enough for tests that aren't about the compiler, and `"v0"` only v0.
- The approval screen shows the source, not the module, so it can't protect from a wrong compiler. The comparison only says so in the log; the program is used.
- **The one in the language is a function that the host applies** (`compile-thread.mjs`), not a program. It has no effects and no
  endpoints, and the boundary has nothing to do with it. The host knows that a `Bytes` is one string in a constructor.
- `primordial compiler -o DIR` writes it as a module, with the sources of the prelude and the libraries.
- **The commands** `build`, `check`, `run` and `serve` have the same choice, `--with both|v0|own`, and compare by default, too. Without v0 they say that
  nothing was compared. `parse` only uses the one in the language.
- **Its thread is kept**, because the prelude is read and checked only once, and compiles one program at a time. Cancelling, the
  binding's `timeoutMs` and a trap end it, and the next program gets another: a trap can leave half-evaluated values behind.
- Nesting is limited by the stack: in Chromium it fails somewhere between 200 and 400 parentheses, which v0 accepts, so with `"both"` that is reported
  as a disagreement. The program can't be compiled then.
- Stored versions that no longer fit the host are always compiled again by the one in the language.

### Threads (`host/program.mjs`, `host/evaluate.mjs`, `host/thread.mjs`)

- **Each version runs in a worker thread of its own**; the kernel, grants and endpoints stay on
  the main thread. Program values never leave the worker: requests and responses cross as plain
  data, and the state of a swap as `toExact`/`fromExact` (`wire.mjs`), which lose nothing.
- **So the kernel can stop a version that computes for ever** (`compute` in `kernel.mjs`). One
  on trial is rolled back when a single step takes longer than the `self` binding's
  `trialTimeoutMs` (10 s by default). Otherwise there is no limit, because a long
  computation can be legitimate, but Ctrl-C stops a program that is computing and doesn't
  get to the key within a second. The key is used up by that, so on trial it goes back to the
  old version instead of quitting it.
- Only computing is limited. A version that performs effects in an endless loop is not caught.
- Running out of memory ends the worker, not the host, and counts as a failure like a trap.

### Keeping versions (`host/versions.mjs`, `host/store.mjs`, `host/directory.mjs`)

- The `self` binding's `"versions": "DIR"` (relative to the bindings file) says where. Without
  it they are kept in memory, so everything but restarting works the same.
- **Blobs** (source, module, and a manifest with the hashes of both, which names the
  artifact) are stored under their SHA-256, and checked when read. **The list of versions** is
  numbered and append-only: going back adds the old artifact at the end again, so the
  latest version is always the last entry and nothing is ever lost.
- **A version is recorded when it confirms**, never during its trial.
- **What `primordial run FILE` starts** (`Versions.choose`): the latest version, unless FILE
  was edited since it was last recorded; then FILE is recorded and becomes the latest. If the
  latest version has the same source as FILE, the freshly compiled one is used, so compiler
  changes take effect. `--version N` and `--fresh` override this.
- **A trial runs `resume`, but the next start runs `main`**, so a confirmed version can
  still fail to start. The error then says how to get out with `--version` or `--fresh`.
- Stored versions run as the modules they were compiled to, with their own prelude. **A change to the
  boundary with the host can break them**: operations and their requests, the order of the constructors
  of `Eff`, `Wire` and `Resolver`, module exports. So every module has the number of the boundary that it was
  compiled for, in a custom section. **Increase it with such a change**, in both `hostBoundary`
  (`Codegen/Wasm.hs`) and `BOUNDARY` (`host/boundary.mjs`). A new operation alone doesn't need it.
  - `Versions.load` compiles a version with another number, or none, again from its source. The result is
    another artifact; when the program starts from it, it is recorded as a new version, so that this
    happens once. If the source no longer compiles, the version is refused, with the errors.
  - A change of the language or the prelude alone doesn't need a new number: older versions still run,
    even if their sources no longer compile. When a change to such a version doesn't compile, the
    compiler endpoint adds that the source it started from doesn't either (`base` in `compiler.mjs`).
- A store is four asynchronous operations (`getBlob`, `putBlob`, `entries`, `addEntry`) that
  IndexedDB can also provide. Keep the rules in `versions.mjs`, not in a store.
- In the language: `selfVersions` lists them, `selfSwap` takes their artifacts (with approval
  and trial as usual), and `selfSwapNoted` adds a note for the list. Notes come from
  the program, so the approval screen doesn't show them.

### The self-changing chat bot (`examples/chat.prim`)

- The model gets a short guide to the language (`guide`) and the whole source, and replies
  with only the top-level definitions it changes; `merge` puts them in by name (an import goes to
  the top, or replaces the one of the same module). Those after a line `module Shapes` go into that module,
  which is new if there is none. Those without such a line go to the program itself, or to the only
  module that defines them already. It
  can't delete a definition. An instance counts as the same if its class and type are. `Powers` is the row of everything the bot may use, so a change that
  needs a new effect has to change it, which shows on the approval screen.
  Compile errors go back to the model, four attempts in all. **When the language changes, update `guide`.**
- The new version stays on trial until the next message is sent, which is what makes
  `/undo` and recovery from a crash work. `/versions` goes back further.
- Thinking stays on the screen, dim, above the answer it led to (`Turn`), and is handed over in a
  swap, but it is never sent back to the model. A reply that fails is dropped as a whole.
- `gpt-oss` (20B) manages small changes in about 20 seconds; `qwen3-vl:4b-instruct` failed
  the simplest one tried. The bindings set Ollama's `num_ctx`, because its default
  context silently cuts off the source, and `num_predict`, because the small model can repeat
  itself without end (it does for `/change call me john`).
- Every string on the screen goes through `printable` in `layout.mjs`: program and model
  text must never reach the terminal as control characters.
- **Columns, not characters** (`host/tui/width.mjs`): CJK and most emoji take two, accents none.
  Terminals disagree about some, so the ANSI terminal puts the cursor in the right column again
  after every character that isn't ASCII, and has automatic line breaks off. So no text can push
  code out of sight on the approval screen, even if the table of widths is wrong.

### In a browser (`host/server.mjs`, `host/browser/`)

- **The kernel, grants, approval screen and version rules run in the page**, and the program in a
  web worker (`browser/worker.mjs`), and so does the compiler in the language itself (`browser/compile-worker.mjs`).
  The server compiles with v0 to compare, talks to language models, keeps the
  versions and serves the files; `browser/remote.mjs` is the page's side of that (model replies
  are relayed piece by piece, as lines of JSON). The page is told the names and interfaces of the
  bindings but not what is behind them (`publicBinding`), so keep it that way when bindings get
  new fields.
- **Whoever can use the server can use the models and the compiler, and install versions** that
  `primordial run` starts later without asking. So every path starts with a
  random token, `Host` must be localhost (against DNS rebinding), and POST requests, which are
  the ones that do something, need the page's own `Origin`.
- `--listen 0.0.0.0` is for a container with a published port. The page still has to be opened as
  localhost, whatever the port: browsers only give it `crypto.subtle` there.
- **The terminal** (`browser/terminal.mjs`) turns the rows of `layout.mjs` into text nodes. Every
  character that isn't ASCII gets a cell of exactly the columns `width.mjs` counts, because fonts
  disagree about widths; so nothing can be pushed out of sight, which the approval screen depends on.
- Events of both terminals go through `tui/events.mjs`, so Ctrl-C and `takeOver` work the same.
  Text arrives from a hidden textarea (for input methods); `browser/keys.mjs` names other keys.
- A `tui` binding is the page's terminal, whatever its `implementation`. There is one per page.
- **Versions are shared with `primordial run`:** the page uses the server's directory store
  through four relayed operations. The server checks that hashes and numbers are what they
  should be, because they become names of files.
- Reloading the page starts the program again, by the usual rules (`Versions.choose`). An edit to
  FILE is only seen when `serve` is started again. `--version` and `--fresh` are applied once,
  when the server starts.

### Testing the host

`stack test` also runs `node --test` over `host/test/` (layout, key decoding, the
ANSI terminal against a fake TTY, the LLM adapters against local HTTP servers, wire
round trips), and the Haskell specs run whole programs under the headless host with
the fake model (`test/Primordial/EffSpec.hs`, `CodegenSpec.hs`). To test the prelude's private parts, or
send the host a request that no program can make, use `runMainInside` and `runProgramInside`: there
nothing of the prelude is private (`Open` in `test/Primordial/Own.hs`; the command doesn't offer it).
Tests of what programs do, and of their errors, use the compiler in the language itself, through `Primordial.Own`, which keeps one Node process
(`host/test/compiler/answer.mjs`) for it. Only `SelfHosted/` uses v0, and what needs the generators in
`Syntax/Gen.hs`. The specs in `Syntax/` and `StrictnessSpec` have the written expectations for single passes, and test the compiler in the language itself. The headless
terminal's script accepts `{"wait": ms}` and `{"until": "text on screen"}` (prefer it: it is
faster and doesn't depend on timing, but the text has to stay on the screen for some
milliseconds), its `answers` are the keys for the approval screen (used up across approvals),
and the fake model `delayMs`, which is how the tests make a reply arrive after (or be cancelled
before) some keystrokes. A fake reply can also be a list of pieces, pauses and failures
(`["a", {"thinking": "b"}, {"wait": 50}, {"error": "c"}]`). To see the real terminal path, drive `primordial run examples/chat.prim` in a pty (Python's `pty` +
`pyte`) against a local fake Ollama server; this was done by hand, it is not in the
suite.

`host/test/compiler/check.mjs` compares the two compilers in the host, also with one that is deliberately wrong (`CompilerSpec.hs`
starts it). `host/test/browser/check.mjs` runs programs in headless Chromium and Firefox, served by the real
command (`check-chromium.mjs` and `check-firefox.mjs` start it). `driver.mjs` says what a driver
has to offer; `chromium.mjs` uses the DevTools protocol and `firefox.mjs` WebDriver BiDi, with real
key events, clipboard and input method in both. `BrowserSpec.hs` runs them, or reports `PENDING` for a
browser that isn't installed (`firefox-esr` in Debian). Tests that use the clipboard or an input method
have to run one after the other. Every wait needs a deadline (`page.until`, `page.holds`), or a failure
hangs the suite. Safari was only tried by hand (2026-12-29), without an input method.
