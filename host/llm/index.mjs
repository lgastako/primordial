// Language-model endpoints. Each provider adapter turns a conversation
// (messages with a role and content) into a request to a real service and
// returns the completion text, or throws an Error whose message is shown to
// the program as the failure.

import { ollama } from './ollama.mjs';
import { openai } from './openai.mjs';
import { anthropic } from './anthropic.mjs';
import { fake } from './fake.mjs';

const providers = { ollama, openai, anthropic, fake };

export function createLlm(binding) {
  const make = providers[binding.provider];
  if (!make) throw new Error(`unknown llm provider ${binding.provider}`);
  const adapter = make(binding);
  return { complete: (messages, signal) => adapter(messages, signal) };
}
