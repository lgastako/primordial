# primordial

## Initial Obvious Differences from Haskell

- (:) and (::) are swapped.  `:` means "of type" and `::` is the cons operator.
- All case statements much be complete, it's an error, not a warning to mis a case.
- `Result` instead of `Either`
- `\case` is part of the language: `map (\case ...) xs` for a function that takes its argument apart.
- A program that defines a name the prelude has too must hide the prelude's to use its own:
  `import Prelude hiding (map)`. The prelude's is still there as `Prelude.map`.
- The fields of a record aren't functions: `p.x` reads one, `p { x = 5 }` changes it, and several records can have a
  field `x`. So composition needs spaces: `f . g`.
- Type classes are like Haskell's (`Eq`, `Ord` and `Show`, all three with `deriving`, and `Semigroup`, `Functor`, `Pointed`,
  which has just `pure`, `Applicative` and `Monad`). An
  instance has to be in the module of the class or the type, so there can't be two of them, and definitions
  without parameters or a signature are never generalised over a class.
- Modules must list what they export, and imports are qualified. See below.

## Try it

```
bin/primordial run examples/chat.prim --bindings examples/bindings.json
```

runs a chat bot in a split-window terminal. The program only knows the endpoint
names `Terminal` and `Chat`; `examples/bindings.json` points `Chat` at a local
Ollama, and changing that file (to an OpenAI-compatible service or Anthropic, or
a scripted fake) changes the model without recompiling anything. It needs Node 22
or later (24 is what the tests use), and nothing else: the first time, `bin/primordial` makes the compiler from its
source, which takes some seconds.

The compiler is written in the language itself (`compiler/`) and is made from an older one that is compiled already (`seed/`). Only
the tests need more than Node: `stack test`, because they are written in Haskell.

Set `model` in the bindings to one you have pulled (`ollama list`). If you run the
program in a container instead of on the machine that runs Ollama, point `baseUrl`
at `http://host.docker.internal:11434`, because `localhost` there is the container.
If the container reaches the network through a proxy, Node needs
`NODE_USE_ENV_PROXY=1` to honour it.

The model can also be a program of your own, in any language: `examples/bindings.provider.json`
uses a small one in Python that needs no model at all, and [docs/providers.md](docs/providers.md)
says how to write one.

```
bin/primordial run examples/swap.prim --bindings examples/bindings.swap.json
```

runs a program that edits its own source, compiles it and replaces itself with the
result, carrying its state over.

### Modules

```
bin/primordial run examples/modules.prim --bindings examples/bindings.swap.json
```

runs a program in two files. `examples/Shapes.prim` begins with what it exports:

```haskell
module Shapes (Shape, square, rectangle, area, describe, (<+>)) where
```

`Shape(..)` would export the constructors of the type, too. Without the `(..)` only this module
can make or take apart a `Shape`.

| Import                           | What it gives                                   |
|----------------------------------|-------------------------------------------------|
| `import Shapes`                  | `Shapes.area` and all the rest it exports       |
| `import Shapes as S`             | `S.area` and all the rest                       |
| `import Shapes (Shape, area)`    | `Shape` and `area`, and also `Shapes.` for all  |
| `import Prelude hiding (map)`    | the prelude without `map`                       |

`Eff`, `Handle`, `Resolver`, `Task` and `Op` are abstract like that, too, so no program can see the
tokens in them or make up a request to the host. The module `Handlers` comes with
the compiler, for programs that carry out operations themselves (`examples/handlers.prim`). A
handler gets the handles in the requests it handles, so code that is given an effect and
imports `Handlers` can use whatever the effect uses. Look for that import in code that you
don't trust.

`Map` and `Set` come with the compiler as well: `import Map (Map)` gives the type `Map k v`, and
`Map.insert`, `Map.lookup` and so on, for keys of any type with an instance of `Ord`.
`List` has `sort` and `sortOn`, and `Bytes` is for data that isn't text.

A module `Shapes` is the file `Shapes.prim` next to the program. Because `Shapes.area` is a name,
composing a constructor with a function needs spaces: `Just . f`.

### In a browser

```
bin/primordial serve examples/chat.prim --bindings examples/bindings.json
```

prints an address; open it, and the chat bot runs in the page instead of the terminal. The
address holds a random token, and whoever has it can use the program and the models behind
it. API keys and the rest of the bindings stay with the server. Changes the bot makes to
itself are kept in the same place as with `run`, so each starts from the other's latest
version. `--port` chooses another
port than 8080. In a container, publish the port and add `--listen 0.0.0.0`; then open the
address as `localhost` with the published port. Tested in Chromium and Firefox, and by hand in Safari.

### A program that changes itself

In the chat bot, type for example

```
/change label my messages "john:" instead of "you:"
```

and the model edits the bot's source. You are shown the change; Ctrl-Y installs it and
the conversation carries on in the new version. `/undo` goes back, until you send the
next message. The file on disk isn't touched, but every version is kept, in
`examples/.versions` (the `versions` directory of the `self` binding), and the program
starts from the latest one next time. `/versions` goes back to any earlier one. If you
edit the file, it becomes the latest version. From the command line, `--version N` starts
from another version and `--fresh` from the file, whatever the bot has done to itself. This
needs a capable model: `examples/bindings.gpt-oss.json` works, the small default doesn't.
