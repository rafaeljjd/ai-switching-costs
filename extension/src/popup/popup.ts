/*
 * Toolbar popup: a compact status view plus the withdrawal control.
 *
 * Blinding note: this popup shows the same fields to every participant. It
 * shows the join code, whether the current step is complete, and a withdraw
 * button. It never shows anything that varies by arm — no import status, no
 * plan, nothing conditioned on the configure outcome.
 */

import { UI_COPY } from '../common/copy.ts';
import type { UiState } from '../common/messages.ts';

const app = document.getElementById('app') as HTMLDivElement;

async function send<T = unknown>(message: object): Promise<T> {
  return (await chrome.runtime.sendMessage(message)) as T;
}

function el<K extends keyof HTMLElementTagNameMap>(
  tag: K,
  props: Record<string, unknown> = {},
  children: (Node | string)[] = [],
): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  const { style, ...rest } = props;
  Object.assign(node, rest);
  if (typeof style === 'string') node.setAttribute('style', style);
  for (const child of children) node.append(child);
  return node;
}

const STEP_LABEL: Record<string, string> = {
  show_join_code: 'Share your study code',
  redeem: 'Activate your subscription',
  capture_export: 'Copy your ChatGPT memory',
  configure: 'Configuring your setup',
  verify_deletion: 'Clear your ChatGPT memory',
  endline: 'Final check',
  done: 'All set — running in the background',
};

async function render(): Promise<void> {
  const ui = await send<UiState>({ type: 'GET_UI_STATE' });
  app.replaceChildren();

  if (ui.withdrawn) {
    app.append(el('h2', { textContent: UI_COPY.appName }), el('p', { className: 'muted', textContent: UI_COPY.withdraw.done }));
    return;
  }

  if (!ui.consentRecorded || !ui.enrolled) {
    const open = el('button', { textContent: 'Open study setup' });
    open.addEventListener('click', () => send({ type: 'OPEN_ONBOARDING' }));
    app.append(el('h2', { textContent: UI_COPY.appName }), el('p', { className: 'muted', textContent: 'Setup not finished yet.' }), open);
    return;
  }

  app.append(el('h2', { textContent: UI_COPY.appName }));

  if (ui.joinCode) {
    app.append(
      el('p', { className: 'muted', textContent: UI_COPY.joinCode.title }),
      el('div', { className: 'code', style: 'font-size:1.2rem', textContent: ui.joinCode }),
    );
  }

  app.append(
    el('p', { className: 'status-line', textContent: `Current step: ${STEP_LABEL[ui.currentStepId ?? 'done'] ?? '—'}` }),
  );

  if (ui.currentStepId && ui.currentStepId !== 'done') {
    const resume = el('button', { className: 'secondary', textContent: 'Resume setup' });
    resume.addEventListener('click', () => send({ type: 'OPEN_ONBOARDING' }));
    app.append(resume);
  }

  // A neutral, non-arm-specific hint that the last backend call failed.
  if (ui.lastErrorStep) {
    app.append(el('p', { className: 'status-line', textContent: UI_COPY.errors.offline }));
  }

  const withdraw = el('button', { className: 'secondary', style: 'margin-top:16px', textContent: UI_COPY.withdraw.label });
  withdraw.addEventListener('click', async () => {
    if (!window.confirm(UI_COPY.withdraw.confirm)) return;
    withdraw.disabled = true;
    await send({ type: 'WITHDRAW' });
    await render();
  });
  app.append(withdraw);
}

void render();
