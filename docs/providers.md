# Providers in other languages

A language model (an `llm` endpoint) can be served by a program in any language. The binding
says how to run it:

```json
"Chat": { "interface": "llm", "provider": "process",
          "command": ["python3", "my_llm.py"], "options": { "model": "x" } }
```

`examples/provider.py` is a complete one, and `examples/bindings.provider.json` uses it.

## The process

- The command is run without a shell, in the directory of the bindings file. It has the host's
  environment, **with any API keys in it**, and may do whatever you may do.
- It is started by the first request and then kept. If it ends, the next request starts it again.
- **It has to exit when its stdin ends.** The host closes that to stop it, and sends SIGTERM and
  SIGKILL, two seconds apart, if that doesn't help.
- **stdout is only for the protocol.** Anything else there, such as a stray `print`, ends the process and
  fails the replies under way. Write messages for people to stderr. They appear with the name of the
  endpoint, after the program has ended if it draws on a terminal (then only the last 100 lines).

## The protocol, version 1

Both sides write JSON objects in UTF-8, one on each line. Flush after every line.

First the host says hello, with the `options` of the binding (`{}` if there are none), and the
provider answers with the version it speaks. It may take its time for that, for example to load a model.

```
host      {"protocol":1,"interface":"llm","options":{"model":"x"}}
provider  {"protocol":1}
```

Then come requests, each with an `id` of its own: 1, 2, and so on. The host doesn't wait for the
hello with them. The `role` of a message is `system`, `user` or `assistant`.

```
host      {"id":1,"stream":{"messages":[{"role":"user","content":"hi"}]}}
```

The provider answers with any number of pieces, and then an end or an error:

```
provider  {"id":1,"thinking":"a greeting"}
provider  {"id":1,"text":"Hel"}
provider  {"id":1,"text":"lo"}
provider  {"id":1,"end":true}
```

```
provider  {"id":1,"error":"out of memory"}
```

- A reply without an `end` is never taken for a complete one. If it was cut off, for example by a
  limit of tokens, send an `error`.
- A reply has to have some `text`.
- Several requests can be under way at once. Answer them in any order, also mixed, or one after the other.
- The host may cancel a request at any time with `{"id":1,"cancel":true}`. Nothing has to be sent
  for it any more, and whatever comes is ignored. So a provider may ignore this, at the cost
  of work for nothing.
- Ignore fields and messages that you don't know.
