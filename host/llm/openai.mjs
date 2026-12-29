// OpenAI-compatible chat completions: POST {baseUrl}/chat/completions. The key
// comes from the environment variable the binding names, never from the
// program.
import { postJson } from './http.mjs';

export function openai(binding) {
  const base = (binding.baseUrl ?? 'https://api.openai.com/v1').replace(/\/$/, '');
  return async (messages, signal) => {
    const headers = {};
    if (binding.apiKeyEnv) {
      const key = process.env[binding.apiKeyEnv];
      if (!key) throw new Error(`the environment variable ${binding.apiKeyEnv} is not set`);
      headers.authorization = `Bearer ${key}`;
    }
    const reply = await postJson(`${base}/chat/completions`, { model: binding.model, messages }, headers, signal);
    const text = reply?.choices?.[0]?.message?.content;
    if (typeof text !== 'string') throw new Error('the service sent no message');
    return text;
  };
}
