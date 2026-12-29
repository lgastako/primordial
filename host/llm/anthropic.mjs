// Anthropic's Messages API: POST {baseUrl}/v1/messages, answered with
// server-sent events. System messages go in the separate `system` field.
import { postForEvents, serviceError } from './http.mjs';

export function anthropic(binding) {
  const base = (binding.baseUrl ?? 'https://api.anthropic.com').replace(/\/$/, '');
  const maxTokens = binding.maxTokens ?? 1024;
  return async function* reply(messages, signal) {
    const key = process.env[binding.apiKeyEnv ?? 'ANTHROPIC_API_KEY'];
    if (!key) throw new Error(`the environment variable ${binding.apiKeyEnv ?? 'ANTHROPIC_API_KEY'} is not set`);
    const system = messages.filter((m) => m.role === 'system').map((m) => m.content).join('\n');
    const request = {
      model: binding.model,
      max_tokens: maxTokens,
      messages: messages.filter((m) => m.role !== 'system'),
      stream: true,
    };
    if (system) request.system = system;
    const headers = { 'x-api-key': key, 'anthropic-version': '2023-06-01' };
    let reason = null;
    for await (const event of postForEvents(`${base}/v1/messages`, request, headers, signal)) {
      switch (event?.type) {
        case 'error':
          throw serviceError(event.error);
        case 'content_block_start':
          if (event.content_block?.type === 'text') yield { text: event.content_block.text };
          break;
        case 'content_block_delta':
          if (event.delta?.type === 'thinking_delta') yield { thinking: event.delta.thinking };
          if (event.delta?.type === 'text_delta') yield { text: event.delta.text };
          break;
        case 'message_delta':
          reason = event.delta?.stop_reason ?? reason;
          break;
        case 'message_stop':
          if (reason === 'max_tokens') {
            throw new Error(`the model was stopped after ${maxTokens} tokens, before its reply was complete `
              + '(maxTokens in the binding sets the limit)');
          }
          if (reason === 'model_context_window_exceeded') {
            throw new Error('the conversation and the reply are too long for the model, so the reply is not complete');
          }
          if (reason === 'refusal') throw new Error('the service cut the reply off (refusal)');
          return;
        default:
      }
    }
    throw new Error('the service stopped before the reply was complete');
  };
}
