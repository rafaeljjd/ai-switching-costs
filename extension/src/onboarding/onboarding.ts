/*
 * ============================================================================
 *  ONBOARDING — the participant's whole journey, one step at a time
 * ============================================================================
 *
 *  This page renders whatever step the server says the participant is on. It is
 *  a blinding surface: every branch here must look identical across arms. The
 *  arm-conditional behaviour is entirely on the server (which step, which plan)
 *  and inside the configure phase (which runs silently). This file has no
 *  knowledge of arms and must never gain any.
 *
 *  In particular, the "Configuring your setup…" screen shows a fixed-duration
 *  progress bar driven purely by the (identical-across-arms) duration in
 *  ui.configurePhase. It shows the same words, for the same time, whatever is
 *  happening underneath.
 */

import { CONSENT_COPY, CONSENT_VERSION, EXPORT_PROMPT, UI_COPY } from '../common/copy.ts';
import type { UiState } from '../common/messages.ts';

const app = document.getElementById('app') as HTMLDivElement;

async function send<T = unknown>(message: object): Promise<T> {
  return (await chrome.runtime.sendMessage(message)) as T;
}

async function getUiState(): Promise<UiState> {
  return send<UiState>({ type: 'GET_UI_STATE' });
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

function clear(): void {
  app.replaceChildren();
}

/* -- Consent gate ---------------------------------------------------------- */
// No functionality proceeds until consent is recorded.

function renderConsent(): void {
  clear();
  app.append(
    el('div', { className: 'banner', textContent: CONSENT_COPY.banner }),
    el('h1', { textContent: CONSENT_COPY.title }),
    el(
      'div',
      { className: 'card' },
      CONSENT_COPY.body.map((paragraph) => el('p', { textContent: paragraph })),
    ),
  );

  const agree = el('button', { textContent: CONSENT_COPY.agreeLabel });
  const decline = el('button', { className: 'secondary', textContent: CONSENT_COPY.declineLabel });

  agree.addEventListener('click', async () => {
    agree.disabled = true;
    decline.disabled = true;
    agree.textContent = 'Setting up…';
    const result = await send<{ ok: boolean }>({
      type: 'RECORD_CONSENT',
      consentVersion: CONSENT_VERSION,
      ts: Date.now(),
    });
    if (result.ok) {
      await route();
    } else {
      agree.disabled = false;
      decline.disabled = false;
      agree.textContent = CONSENT_COPY.agreeLabel;
      app.append(el('p', { className: 'status-line', textContent: UI_COPY.errors.generic }));
    }
  });

  decline.addEventListener('click', () => {
    clear();
    app.append(el('h1', { textContent: CONSENT_COPY.title }), el('p', { textContent: CONSENT_COPY.declineMessage }));
  });

  app.append(el('div', { className: 'row' }, [agree, decline]));
}

/* -- Steps ----------------------------------------------------------------- */

function stepCard(title: string, body: string, extra: Node[]): void {
  clear();
  app.append(el('h1', { textContent: title }), el('div', { className: 'card' }, [el('p', { textContent: body }), ...extra]));
}

function renderJoinCode(ui: UiState): void {
  const codeBox = el('div', { className: 'code', textContent: ui.joinCode ?? '········' });
  const copy = el('button', { className: 'secondary', textContent: 'Copy code' });
  copy.addEventListener('click', async () => {
    if (ui.joinCode) await navigator.clipboard.writeText(ui.joinCode);
    copy.textContent = UI_COPY.joinCode.copied;
  });
  const next = el('button', { textContent: 'I pasted my code — continue' });
  next.addEventListener('click', () => advance('show_join_code'));

  stepCard(UI_COPY.joinCode.title, UI_COPY.joinCode.body, [
    codeBox,
    el('div', { className: 'row', style: 'margin-top:12px' }, [copy, el('span', { className: 'spacer' }), next]),
  ]);
}

function renderRedeem(ui: UiState): void {
  const link = el('a', { href: ui.giftLink ?? '#', target: '_blank', rel: 'noopener', textContent: UI_COPY.redeem.linkLabel });
  const status = el('p', {
    className: 'status-line',
    textContent: ui.redemptionComplete ? UI_COPY.redeem.done : UI_COPY.redeem.waiting,
  });
  const next = el('button', { textContent: 'Continue' });
  next.disabled = !ui.redemptionComplete;
  next.addEventListener('click', () => advance('redeem'));

  stepCard(UI_COPY.redeem.title, UI_COPY.redeem.body, [
    el('p', {}, [link]),
    status,
    el('div', { className: 'row' }, [el('span', { className: 'spacer' }), next]),
  ]);

  // Redemption is detected passively; poll the state so the button enables
  // itself when the content script sees the paid session.
  if (!ui.redemptionComplete) schedulePoll();
}

function renderExport(): void {
  const promptBox = el('pre', { className: 'prompt', textContent: EXPORT_PROMPT });
  const copyPrompt = el('button', { className: 'secondary', textContent: UI_COPY.export.copyPromptLabel });
  copyPrompt.addEventListener('click', () => navigator.clipboard.writeText(EXPORT_PROMPT));

  const textarea = el('textarea', { placeholder: UI_COPY.export.placeholder });
  const note = el('p', { className: 'status-line', textContent: UI_COPY.export.note });
  const submit = el('button', { textContent: UI_COPY.export.submitLabel });

  submit.addEventListener('click', async () => {
    const text = textarea.value;
    if (text.trim().length === 0) {
      note.textContent = UI_COPY.export.empty;
      return;
    }
    submit.disabled = true;
    // Hand the text to the worker, which measures it, discards it, and starts
    // the blinded configure phase. Clear our own copy immediately.
    await send({ type: 'SUBMIT_EXPORT', text, ts: Date.now() });
    textarea.value = '';
    await route();
  });

  stepCard(UI_COPY.export.title, UI_COPY.export.body, [
    promptBox,
    el('div', { className: 'row', style: 'margin:8px 0' }, [copyPrompt]),
    textarea,
    note,
    el('div', { className: 'row' }, [el('span', { className: 'spacer' }), submit]),
  ]);
}

/*
 * The blinded phase. A fixed-duration progress bar and fixed copy. This screen
 * is byte-for-byte identical across arms; the only per-participant input is the
 * duration, which the server sets identically for everyone.
 */
function renderConfiguring(ui: UiState): void {
  clear();
  const fill = el('div', { className: 'progress-fill' });
  app.append(
    el('h1', { textContent: UI_COPY.configuring.title }),
    el('div', { className: 'card' }, [
      el('p', { textContent: UI_COPY.configuring.body }),
      el('div', { className: 'progress-track' }, [fill]),
    ]),
  );

  const phase = ui.configurePhase;
  const startedAt = phase?.startedAt ?? Date.now();
  const durationMs = phase?.durationMs ?? 25_000;

  function frame(): void {
    const elapsed = Date.now() - startedAt;
    const ratio = Math.min(1, elapsed / durationMs);
    fill.style.width = `${(ratio * 100).toFixed(1)}%`;
    if (ratio < 1) {
      requestAnimationFrame(frame);
    } else {
      // The phase ends at the fixed duration. Advancing is safe: the worker
      // has already (silently) done or abandoned any import.
      void advance('configure');
    }
  }
  requestAnimationFrame(frame);
}

function renderDeletion(ui: UiState): void {
  const check = el('button', { className: 'secondary', textContent: UI_COPY.deletion.checkLabel });
  const before = el('p', { className: 'status-line', textContent: `${UI_COPY.deletion.beforeLabel}: ${ui.deletionBefore ?? '—'}` });
  const after = el('p', { className: 'status-line', textContent: `${UI_COPY.deletion.afterLabel}: ${ui.deletionAfter ?? '—'}` });
  const next = el('button', { textContent: 'Continue' });

  check.addEventListener('click', () => schedulePoll());
  next.addEventListener('click', () => advance('verify_deletion'));

  stepCard(UI_COPY.deletion.title, UI_COPY.deletion.body, [
    el('p', { className: 'muted', textContent: UI_COPY.deletion.hint }),
    before,
    after,
    el('div', { className: 'row' }, [check, el('span', { className: 'spacer' }), next]),
  ]);
}

function renderEndline(): void {
  const confirm = el('button', { textContent: UI_COPY.endline.confirmLabel });
  confirm.addEventListener('click', () => advance('endline'));
  stepCard(UI_COPY.endline.title, UI_COPY.endline.body, [el('div', { className: 'row' }, [el('span', { className: 'spacer' }), confirm])]);
}

function renderDone(): void {
  clear();
  app.append(el('h1', { textContent: UI_COPY.done.title }), el('div', { className: 'card' }, [el('p', { textContent: UI_COPY.done.body })]));
}

/* -- Routing --------------------------------------------------------------- */

let pollTimer: number | null = null;

function schedulePoll(): void {
  if (pollTimer !== null) return;
  pollTimer = window.setTimeout(async () => {
    pollTimer = null;
    await route();
  }, 2500);
}

async function advance(stepId: string): Promise<void> {
  await send({ type: 'COMPLETE_STEP', stepId, success: true });
  await route();
}

async function route(): Promise<void> {
  const ui = await getUiState();

  if (ui.withdrawn) {
    clear();
    app.append(el('h1', { textContent: UI_COPY.appName }), el('p', { textContent: UI_COPY.withdraw.done }));
    return;
  }

  if (!ui.consentRecorded || !ui.enrolled) {
    renderConsent();
    return;
  }

  // The configure phase takes precedence: if it is running, show it regardless
  // of the nominal step, so the participant always sees the fixed-duration UI.
  if (ui.configurePhase && Date.now() - ui.configurePhase.startedAt < ui.configurePhase.durationMs) {
    renderConfiguring(ui);
    return;
  }

  switch (ui.currentStepId) {
    case 'show_join_code':
      renderJoinCode(ui);
      break;
    case 'redeem':
      renderRedeem(ui);
      break;
    case 'capture_export':
      renderExport();
      break;
    case 'configure':
      // Reached here without an active phase means it already completed.
      renderConfiguring(ui);
      break;
    case 'verify_deletion':
      renderDeletion(ui);
      break;
    case 'endline':
      renderEndline();
      break;
    case 'done':
    default:
      renderDone();
  }
}

void route();
