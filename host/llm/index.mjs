// Language-model endpoints. Each provider adapter turns a conversation
// (messages with a role and content) into a request to a real service, and
// yields the pieces of the reply as they arrive (reply.mjs). It throws an Error
// whose message is shown to the program if the request fails or if the reply
// ended before it was complete.

import { ollama } from './ollama.mjs';
import { openai } from './openai.mjs';
import { anthropic } from './anthropic.mjs';
import { fake } from './fake.mjs';
import { provider as process } from './process.mjs';

const providers = { ollama, openai, anthropic, fake, process };

export function createLlm(binding, io) {
  const make = Object.hasOwn(providers, binding.provider) ? providers[binding.provider] : null;
  if (!make) throw new Error(`unknown llm provider ${binding.provider}`);
  const adapter = make(binding, io);
  return {
    async* stream(messages, signal) {
      let answered = false;
      for await (const piece of adapter(messages, signal)) {
        if (!(piece.thinking || piece.text)) continue;   // services send empty ones too
        if (piece.text) answered = true;
        yield piece;
      }
      if (!answered) throw new Error('the model sent no text');
    },
    close: () => adapter.close?.(),
  };
}
