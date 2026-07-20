import { createHash, randomBytes, randomInt, randomUUID, timingSafeEqual } from 'node:crypto';

/**
 * Join-code alphabet: no I, L, O, 0, or 1. Participants read this off a popup
 * and type it into Qualtrics; ambiguous glyphs cost the study usable rows.
 */
const JOIN_CODE_ALPHABET = 'ABCDEFGHJKMNPQRSTUVWXYZ23456789';
const JOIN_CODE_LENGTH = 8;

export function newParticipantId(): string {
  return randomUUID();
}

export function newToken(): string {
  return randomBytes(32).toString('base64url');
}

export function hashToken(token: string): string {
  return createHash('sha256').update(token, 'utf8').digest('hex');
}

/**
 * A random key and nothing more. It encodes no arm, no participant id, no
 * timestamp, no checksum — 31^8 ≈ 8.5e11 possibilities, drawn from the CSPRNG,
 * uniqueness enforced by the database. Its only job is joining the extension
 * record to the Qualtrics response, server-side.
 */
export function newJoinCode(): string {
  let code = '';
  for (let i = 0; i < JOIN_CODE_LENGTH; i += 1) {
    code += JOIN_CODE_ALPHABET[randomInt(0, JOIN_CODE_ALPHABET.length)];
  }
  return code;
}

export function newEventId(): string {
  return randomUUID();
}

/** Constant-time comparison, so admin-token guessing cannot be timed. */
export function safeEqual(a: string, b: string): boolean {
  const bufferA = Buffer.from(a, 'utf8');
  const bufferB = Buffer.from(b, 'utf8');
  if (bufferA.length !== bufferB.length) return false;
  return timingSafeEqual(bufferA, bufferB);
}
