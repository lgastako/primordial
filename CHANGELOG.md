# Changelog for `primordial`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

- A site for the language, in `docs/`, for GitHub Pages.
- **Changed:** the command is `bin/primordial`, a Node script that uses this source directory. It makes the compiler from its source
  when that has changed.
- **Removed:** the compiler in Haskell, and with it the comparison of the two: `--with`, and `"with"` and `"command"` in the bindings
  of a compiler. The tag `v0` is the last commit that has it.
- **Changed:** `parse` uses the compiler in the language itself, so `--ast` prints the tree with the names that it has there.
- `do` works for every monad, also a program's own. `primordial parse` shows it as it was written, and a statement
  that has the wrong type, or an effect that isn't allowed, is reported where it is.
- **Changed:** a `do` block without a signature or parameters needs a use that says which monad it is for.
- Classes of type constructors: `Functor` (`map`), `Pointed` (`pure`), `Applicative` (`<*>`) and `Monad` (`>>=`), each with
  the one before as its superclass, with instances for lists, `Maybe`, `Result e` and `Eff r`. `Fold a`, `Task` and
  `Stream r e` are functors. Programs can declare such classes, too, and types with constructors as parameters.
  `[]` in a type is the constructor of lists, and a synonym can stand for a constructor: `type Program = Eff Powers`.
- **Changed:** `map` works for every `Functor` and `pure` for every `Pointed`, so a definition without parameters that is just
  `pure x` needs a signature to be used for more than one type.
- **Changed:** `>>=`, `<*>` and the names of the four classes belong to the prelude.
- **Fixed:** a type variable could stand for a row of effects, if `m a b` was compared with `Eff r x`.
- Type classes: `class`, `instance`, constraints in types (`Eq a => a -> a -> Bool`), superclasses, defaults and
  `deriving (Eq, Ord, Show)`. The prelude has `Eq`, `Ord` (with `compare` and `data Ordering`), `Show` and `Semigroup`
  (`<>`, now also for lists).
- **Changed:** values of your own types can only be compared if they have instances, so add `deriving (Eq, Ord)`.
  Comparing functions or effects is a compile error, and no longer stops the program.
- **Changed:** `Eq`, `Ord`, `Show`, `Semigroup`, `Ordering`, `LT`, `EQ`, `GT`, `compare`, `show` and `showArg` are names of the
  prelude, so programs that define one of them have to hide it.
- Records: `data Point = Point { x : Int, y : Int }`, `Point { x = 1, y = 2 }`, `p.x`, `p { x = 5 }`, and the pattern
  `Point { x = n }`; `{ x }` is short for `{ x = x }`. Fields have a namespace of their own, and the type of `p`
  says which record's `x` it is. `T(..)` in an export list includes the fields.
- **Changed:** `f.g` is the access to a field, so composition always needs spaces: `f . g`.
- **Changed:** a row of effects is only accepted where one belongs, and a type only where a type does. So
  `Maybe {Llm}`, `Eff Int ()`, `Eff Llm ()` and `f : Powers` are errors. Whether a parameter of a type is a
  row is inferred from its declaration; if nothing in it says so, it has to be marked: `data Tag {r} = Tag`.
- **Fixed:** a mistake in a type synonym was reported again for every use of it.
- **Fixed:** a handler for `tuiDrawOp` saw `StyledLines` as `Lines` if none of the lines was dim.
- Stored versions of a program that were compiled for another version of the host are noticed, and compiled
  again from their source before they run. **Changed:** if the source no longer compiles, the version is
  refused with the reason. That includes all versions from before this change, even if they still ran.
- When a change to a program doesn't compile, the compiler says if the program didn't before the change either.
- **Changed:** `Eff`, `Op`, `Task`, `Resolver` and `Handle` are abstract. Programs can't take them apart
  or make them up, and `perform` and the codecs that show tokens are private. So are helpers of
  the prelude such as `digit` and `decodeAt`, whose names programs can now use freely.
- **Changed:** handlers have to be imported: `import Handlers (Clause, handling, on)`. The module comes with
  the compiler, and no module or file of a program can have its name. `ownHandle` and `ownOp` are for
  endpoints and operations that a program provides itself; the host never takes them for its own.
- **Changed:** comparing two effects that ask for something stops the program, as comparing functions does
  (which now says so). Code that was given an effect could find out the handles in it that way.
- Modules: `module Shapes (Shape(..), area) where` in a file `Shapes.prim` next to the program, with an
  export list that can keep the constructors of a type private. `import Shapes`, `import Shapes as S` and
  `import Shapes (area)`. The files are joined into one text, which is what a program sees as its
  source, what versions are made of and what the approval screen shows, with the module that each
  change is in. An edit to an imported file counts as an edit to the program.
- The prelude's names can always be written as `Prelude.map`, also if they are hidden.
- **Changed:** `Just.f` is now a name in a module, so composition needs spaces there: `Just . f`.
- **Changed:** the `prim` functions (`primStrLen` and the like) can only be used by the prelude.
- The chat bot's `/change` can add modules and change definitions in them.
- A program can't change the prelude any more by defining one of its names, or break it. To use its own
  definition it has to hide the prelude's: `import Prelude hiding (map)`. Types of the same name in
  the program and the prelude are different types.
- `primordial serve FILE --bindings B.json` serves a program to a browser, where it runs in a
  web worker with a terminal or console drawn by the page. Compiling and language models are
  relayed to the server, so keys stay there. Versions are shared with `primordial run`, and
  `--version N` and `--fresh` work the same.
- A reply that Ollama cuts off (`num_predict`) is an error, and the example bindings set that
  limit, so a small model that repeats itself no longer keeps the chat bot waiting for ever.
- Interrupting `primordial` no longer leaves its Node process running.
- `splitOn`, `splitLines` and `concatStrings` no longer use the stack in proportion to the
  length of the text, so long lines are safe on the small stacks that browsers have.
- Programs run in a worker thread, so one that computes for ever can be stopped: on trial after
  `trialTimeoutMs` (in the `self` binding, 10 s by default), and otherwise with Ctrl-C.
  The 256 MB stack no longer depends on `ulimit` (tested on Linux only).
- Changes last: the host keeps every installed version of a program, if the `self`
  binding names a directory (`versions`), and starts from the latest one, or from the
  file if that has been edited. `primordial run` has `--version N` and `--fresh`.
  `selfVersions` lists them and `selfSwapNoted` adds a note; the chat bot has `/versions`.
- The chat bot can rewrite itself: `/change <what you want>`, and `/undo`.
- The kernel shows the diff and asks for approval before a new version runs. A
  `self` binding has to say on which terminal, or that nobody is asked (`approve`).
- Text drawn on a terminal can no longer contain control characters.
- Ollama bindings accept `options`, such as `num_ctx`.
- Hot swap: a program can compile a new version of itself (`compileSource`) and be
  replaced by it (`selfSwap`), handing over its state. The old version carries on if
  the new one fails before `selfConfirm`. See `examples/swap.prim`.
- Resolvers, handles and tasks are now unguessable tokens checked by the host, so
  `narrow` contains code that isn't trusted. `narrow` is an effect, and
  `rootResolver` is gone.
- `primordial run` checks the type of `main` (and of `resume`); `build --program`
  does too.
- Laziness: arguments, constructor fields and `let`/`where`/top-level values are
  evaluated when first needed, and at most once. Recursive values and infinite
  data work. Strictness analysis keeps accumulator loops in constant space.
  `seq` and `$!` force evaluation, and `foldl` evaluates its accumulator.
- `primordial run` gives programs a 256 MB stack, and reports a stack overflow as a
  runtime error.
- Concurrency: background tasks (`spawn`, `awaitAny`, `cancelTask`) in the prelude
  and host. The chat bot now keeps taking keystrokes while the model thinks, and
  Escape cancels the request (which aborts the HTTP call). The node host also
  fails clearly on a Node older than 22, and no longer exits silently when run
  from a symlinked temp directory (macOS).
- Front end: layout-sensitive parser for the core syntax, fixity resolution,
  a round-tripping pretty-printer, and `primordial parse FILE [--ast]`.
- Swap `:` and `::`: `:` is now "has type" and `::` is list cons.
- Infix constructor declarations: `data L a = Nil | a :+ L a`.
- Multiple fixity declarations for an operator in one scope are an error.
- Fix parsing of type annotations in case guards: `y | p : Bool -> z`.
- Fix parsing time being quadratic in line length.
- Scope checking (`Primordial.Syntax.Scope`) and dependency analysis
  (`Primordial.Syntax.Deps`), and `primordial check FILE`.

## 0.1.0.0 - YYYY-MM-DD
- Type checker (`Primordial.Typecheck`): Hindley-Milner inference with
  let-polymorphism, algebraic data types, type synonyms, signatures (rigid
  type variables, polymorphic recursion) and annotations. `primordial check`
  now runs it; `--types` prints the inferred types.
- The built-in names now live in `Primordial.Syntax.Builtins`, with their types.
- Exhaustiveness checking (`Primordial.Typecheck.Exhaustive`) for `case`,
  multi-clause functions, lambda patterns and guards; `primordial check` runs it
  on programs that type check.
- Type checker and exhaustiveness pass (see `primordial check`).
- Code generation to WasmGC (`primordial build`), with our own WASM encoder, run
  under Node.
- `do` notation, an `Eff` type with a host trampoline, named typed endpoints
  resolved through a `Resolver`, a language prelude (`prelude/Prelude.prim`).
- A JavaScript host (`primordial run`): bindings file, Ollama, OpenAI-compatible
  and Anthropic adapters, a headless and an ANSI terminal.
- `examples/chat.prim`: a split-window chat bot.
