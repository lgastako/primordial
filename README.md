# primordial

## Initial Obvious Differences from Haskell

- (:) and (::) are swapped.  `:` means "of type" and `::` is the cons operator.
- All case statements much be complete, it's an error, not a warning to mis a case.
- `Result` instead of `Either`

## Try it

```
primordial run examples/chat.prim --bindings examples/bindings.json
```

runs a chat bot in a split-window terminal. The program only knows the endpoint
names `Terminal` and `Chat`; `examples/bindings.json` points `Chat` at a local
Ollama, and changing that file (to an OpenAI-compatible service or Anthropic, or
a scripted fake) changes the model without recompiling anything. It needs Node 22
or later (24 is what the tests use).
