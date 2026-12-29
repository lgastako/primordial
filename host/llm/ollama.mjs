// Ollama's chat API: POST {baseUrl}/api/chat.
import { postJson } from './http.mjs';

export function ollama(binding) {
  const base = (binding.baseUrl ?? 'http://localhost:11434').replace(/\/$/, '');
  return async (messages, signal) => {
    const reply = await postJson(`${base}/api/chat`, {
      model: binding.model,
      messages,
      stream: false,
    }, {}, signal);
    const text = reply?.message?.content;
    if (typeof text !== 'string') throw new Error('ollama sent no message');
    return text;
  };
}
