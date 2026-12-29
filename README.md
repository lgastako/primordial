# primordial

## Initial Obvious Differences from Haskell

- (:) and (::) are swapped.  `:` means "of type" and `::` is the cons operator.
- All case statements much be complete, it's an error, not a warning to mis a case.
- `Result` instead of `Either`
- A program that defines a name the prelude has too must hide the prelude's to use its own:
  `import Prelude hiding (map)`. There are no other imports yet.

## Try it

```
primordial run examples/chat.prim --bindings examples/bindings.json
```

runs a chat bot in a split-window terminal. The program only knows the endpoint
names `Terminal` and `Chat`; `examples/bindings.json` points `Chat` at a local
Ollama, and changing that file (to an OpenAI-compatible service or Anthropic, or
a scripted fake) changes the model without recompiling anything. It needs Node 22
or later (24 is what the tests use).

Set `model` in the bindings to one you have pulled (`ollama list`). If you run the
program in a container instead of on the machine that runs Ollama, point `baseUrl`
at `http://host.docker.internal:11434`, because `localhost` there is the container.
If the container reaches the network through a proxy, Node needs
`NODE_USE_ENV_PROXY=1` to honour it.

```
primordial run examples/swap.prim --bindings examples/bindings.swap.json
```

runs a program that edits its own source, compiles it and replaces itself with the
result, carrying its state over.

### In a browser

```
primordial serve examples/chat.prim --bindings examples/bindings.json
```

prints an address; open it, and the chat bot runs in the page instead of the terminal. The
address holds a random token, and whoever has it can use the program and the models behind
it. API keys and the rest of the bindings stay with the server. Changes the bot makes to
itself are kept in the same place as with `run`, so each starts from the other's latest
version. `--port` chooses another
port than 8080. In a container, publish the port and add `--listen 0.0.0.0`; then open the
address as `localhost` with the published port. Tested in Chromium only.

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
