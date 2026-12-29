#!/usr/bin/env python3
"""A language model in Python for `primordial run`, without any dependencies.

It isn't much of a model: it turns what you say into a question. See docs/providers.md for
the protocol, and bindings.provider.json for how to use it. To put a real model behind it,
change `reply`.
"""

import json
import sys
import time


def reply(messages, options):
    """Yield the pieces of the reply to a conversation: ("thinking" or "text", string)."""
    said = messages[-1]["content"].strip().rstrip(".!?")
    swapped = {"i": "you", "my": "your", "me": "you", "am": "are", "you": "I", "your": "my"}
    yield "thinking", f"They said something with {len(said.split())} words. I'll ask about it."
    for word in ["Why", "do", "you", "say", "that"] + [swapped.get(w.lower(), w) for w in said.split()]:
        time.sleep(options.get("delay", 0.05))
        yield "text", word + " "
    yield "text", "?"


def send(message):
    # stdout is only for the protocol; print anything else to sys.stderr.
    print(json.dumps(message), flush=True)


def main():
    hello = json.loads(sys.stdin.readline())
    send({"protocol": 1})
    # Ends when the host does. Requests are answered one after the other here, so
    # cancelling one has no effect: the host ignores what still comes.
    for line in sys.stdin:
        request = json.loads(line)
        if "stream" not in request:
            continue
        number = request["id"]
        try:
            for kind, piece in reply(request["stream"]["messages"], hello["options"]):
                send({"id": number, kind: piece})
            send({"id": number, "end": True})
        except Exception as e:
            send({"id": number, "error": str(e)})


if __name__ == "__main__":
    try:
        main()
    except (KeyboardInterrupt, BrokenPipeError):
        sys.exit(0)
