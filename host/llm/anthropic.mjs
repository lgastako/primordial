// Anthropic's Messages API: POST {baseUrl}/v1/messages. System messages go in
// the separate `system` field.
import { postJson } from './http.mjs';

export function anthropic(binding) {
  const base = (binding.baseUrl ?? 'https://api.anthropic.com').replace(/\/$/, '');
  return async (messages, signal) => {
    const key = process.env[binding.apiKeyEnv ?? 'ANTHROPIC_API_KEY'];
    if (!key) throw new Error(`the environment variable ${binding.apiKeyEnv ?? 'ANTHROPIC_API_KEY'} is not set`);
    const system = messages.filter((m) => m.role === 'system').map((m) => m.content).join('\n');
    const body = {
      model: binding.model,
      max_tokens: binding.maxTokens ?? 1024,
      messages: messages.filter((m) => m.role !== 'system'),
    };
    if (system) body.system = system;
    const reply = await postJson(`${base}/v1/messages`, body, {
      'x-api-key': key,
      'anthropic-version': '2023-06-01',
    }, signal);
    const text = (reply?.content ?? []).filter((b) => b.type === 'text').map((b) => b.text).join('');
    if (!text) throw new Error('the service sent no text');
    return text;
  };
}
