// Ollama's chat API: POST {baseUrl}/api/chat. The binding's `options` are passed
// on; set num_ctx for long conversations, since Ollama silently drops what
// doesn't fit in its default context, and num_predict, since small models can get
// into a loop and there is no other limit to a reply.
import { postJson } from './http.mjs';

export function ollama(binding) {
  const base = (binding.baseUrl ?? 'http://localhost:11434').replace(/\/$/, '');
  return async (messages, signal) => {
    const reply = await postJson(`${base}/api/chat`, {
      model: binding.model,
      messages,
      stream: false,
      ...(binding.options ? { options: binding.options } : {}),
    }, {}, signal);
    if (reply?.done_reason === 'length') {
      throw new Error(`the model was stopped after ${reply.eval_count} tokens, before its reply was complete`);
    }
    const text = reply?.message?.content;
    if (typeof text !== 'string') throw new Error('ollama sent no message');
    return text;
  };
}
