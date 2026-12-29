// OpenAI-compatible chat completions: POST {baseUrl}/chat/completions, answered
// with server-sent events. The key comes from the environment variable the
// binding names, never from the program.
import { postForEvents, serviceError } from './http.mjs';

export function openai(binding) {
  const base = (binding.baseUrl ?? 'https://api.openai.com/v1').replace(/\/$/, '');
  return async function* reply(messages, signal) {
    const headers = {};
    if (binding.apiKeyEnv) {
      const key = process.env[binding.apiKeyEnv];
      if (!key) throw new Error(`the environment variable ${binding.apiKeyEnv} is not set`);
      headers.authorization = `Bearer ${key}`;
    }
    const request = { model: binding.model, messages, stream: true };
    let reason = null;
    for await (const event of postForEvents(`${base}/chat/completions`, request, headers, signal)) {
      if (event?.error) throw serviceError(event.error);
      const choice = event?.choices?.[0];
      // Thinking isn't part of the original API; services that show it use one of these.
      const thinking = choice?.delta?.reasoning_content ?? choice?.delta?.reasoning;
      if (thinking) yield { thinking };
      if (choice?.delta?.content) yield { text: choice.delta.content };
      reason = choice?.finish_reason ?? reason;
    }
    if (reason === null) throw new Error('the service stopped before the reply was complete');
    if (reason === 'length') throw new Error('the model reached its limit of tokens before its reply was complete');
    if (reason === 'content_filter') throw new Error('the service cut the reply off (content_filter)');
  };
}
