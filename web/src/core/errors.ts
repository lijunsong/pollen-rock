import type { ErrorCode } from '../protocol/messages';

/** The server understood the request and refused it, or could not carry it out. */
export class ApiError extends Error {
  override name = 'ApiError';
  constructor(
    readonly code: ErrorCode,
    message: string,
  ) {
    super(message);
  }
}

/** No answer. What was asked may have been done all the same. */
export class ConnectionError extends Error {
  override name = 'ConnectionError';
  constructor() {
    super('Cannot reach the server. Is pollen-rock still running?');
  }
}

export function isNotFound(error: unknown): boolean {
  return error instanceof ApiError && error.code === 'not_found';
}

/** Something else is there, or changed meanwhile. */
export function isConflict(error: unknown): boolean {
  return error instanceof ApiError && error.code === 'conflict';
}

export function messageOf(error: unknown): string {
  return error instanceof Error ? error.message : String(error);
}
