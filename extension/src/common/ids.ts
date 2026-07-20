/** Ids for events and sessions. crypto.randomUUID is available in workers and service workers. */

export function newEventId(): string {
  return crypto.randomUUID();
}

export function newSessionId(): string {
  return crypto.randomUUID();
}
