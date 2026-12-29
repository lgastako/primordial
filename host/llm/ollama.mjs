// Ollama's chat API: POST {baseUrl}/api/chat, which answers with a line of JSON
// for every piece. The binding's `options` are passed on; set num_ctx for long
// conversations, since Ollama silently drops what doesn't fit in its default
// context, and num_predict, since small models can get into a loop and there is
// no other limit to a reply.
import { postForJsonLines, serviceError } from './http.mjs';

export function ollama(binding) {
  const base = (binding.baseUrl ?? 'http://localhost:11434').replace(/\/$/, '');
  return async function* reply(messages, signal) {
    const request = {
      model: binding.model,
      messages,
      stream: true,
      ...(binding.options ? { options: binding.options } : {}),
    };
    for await (const part of postForJsonLines(`${base}/api/chat`, request, {}, signal)) {
      if (part?.error !== undefined) throw serviceError(part.error);
      const { thinking, content } = part?.message ?? {};
      if (thinking) yield { thinking };
      if (content) yield { text: content };
      if (part?.done_reason === 'length') {
        throw new Error(`the model was stopped after ${part.eval_count} tokens, before its reply was complete`);
      }
      if (part?.done) return;
    }
    throw new Error('ollama stopped before the reply was complete');
  };
}
