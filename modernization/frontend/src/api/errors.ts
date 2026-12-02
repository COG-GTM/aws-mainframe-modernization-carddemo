import type { components } from './auth-service/schema';

/** architecture.md section 9: the body of every non-2xx response. */
export type ErrorEnvelope = components['schemas']['ErrorEnvelope'];

export function isErrorEnvelope(value: unknown): value is ErrorEnvelope {
  return (
    typeof value === 'object' &&
    value !== null &&
    typeof (value as ErrorEnvelope).code === 'string' &&
    typeof (value as ErrorEnvelope).message === 'string'
  );
}
