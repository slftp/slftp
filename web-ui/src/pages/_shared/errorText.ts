import { isAxiosError } from 'axios';

// Readable message for a failed API call: the server's errorText if it sent one.
export function errorText(error: unknown): string {
  if (isAxiosError(error)) {
    const data: unknown = error.response?.data;
    const record = data && typeof data === 'object' ? data as Record<string, unknown> : undefined;
    const text = typeof data === 'string' ? data : record?.errorText ?? record?.error;
    const status = error.response?.status;
    if (typeof text === 'string' && text.trim()) return status ? `${text.trim()} (HTTP ${status})` : text.trim();
    return error.message;
  }
  return error instanceof Error ? error.message : String(error);
}
