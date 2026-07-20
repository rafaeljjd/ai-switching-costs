/*
 * ============================================================================
 *  PARTICIPANT-FACING COPY — *** ALL PLACEHOLDERS. OWED BY THE TEAM. ***
 * ============================================================================
 *
 *  Every string in this file is user-visible, which makes it a blinding
 *  surface: it must read identically for every participant regardless of
 *  condition. Nothing here may be conditioned on the step program, the plan
 *  code, or anything else that varies.
 *
 *  Three items are outstanding:
 *    1. CONSENT_COPY      — IRB-approved consent text.
 *    2. EXPORT_PROMPT     — the structured memory-export prompt.
 *    3. Category names inside EXPORT_PROMPT must match MEMORY_CATEGORIES in
 *       shared/src/taxonomy.ts, or export metadata will parse as uncategorised.
 *
 *  CONSENT_VERSION must be bumped whenever CONSENT_COPY changes: it is
 *  recorded per participant, so the analysis can tell who consented to what.
 */

export const CONSENT_VERSION = 'PLACEHOLDER-v0';

export const CONSENT_COPY = {
  title: 'Research consent',
  banner:
    'PLACEHOLDER TEXT — not IRB-approved. Replace before any participant sees this screen.',
  body: [
    'You are being asked to take part in a research study about how people use AI assistants.',
    'If you agree, this extension will record, for each message you send to ChatGPT or Claude: the date and time, which assistant you used, how long your message was, and an automatically assigned category describing the kind of task (for example "coding" or "writing").',
    'The extension does NOT record the words you type. Your messages are analysed on your own computer and discarded immediately; only the category label leaves your device. The same is true of the memory summary you will be asked to copy across: it is measured and discarded, never stored or sent anywhere.',
    'Taking part is voluntary. You can withdraw at any time from the extension menu, which deletes your data from our records.',
  ],
  agreeLabel: 'I agree to take part',
  declineLabel: 'No thanks',
  declineMessage:
    'No problem — nothing has been recorded. You can close this tab and remove the extension from Chrome.',
} as const;

/**
 * PLACEHOLDER. The real prompt must instruct ChatGPT to (a) strip personally
 * identifying details and (b) group items under exactly the MEMORY_CATEGORIES
 * headings, because the metadata parser keys off those headings.
 *
 * The participant runs this in ChatGPT themselves and pastes the result back.
 * The extension never sends it to ChatGPT — see docs/BLINDING.md and the
 * no-automation constraint.
 */
export const EXPORT_PROMPT = `PLACEHOLDER — replace with the approved export prompt.

Please summarise everything you remember about me, organised under exactly these headings:

## INSTRUCTIONS
## IDENTITY
## CAREER
## PROJECTS
## PREFERENCES

Use one "- " bullet per remembered item. Leave a heading empty if you remember
nothing for it. Do not include my name, email address, phone number, street
address, employer name, or any other detail that could identify me personally —
describe those generically instead (for example "works in academic research"
rather than a named institution).`;

export const UI_COPY = {
  appName: 'AI Usage Study',

  joinCode: {
    title: 'Your study code',
    body: 'Copy this code and paste it into the survey when asked. It is how we link your survey answers to your participation.',
    copied: 'Copied',
  },

  redeem: {
    title: 'Activate your Claude subscription',
    body: 'Open the link below and follow Claude’s steps to activate your subscription. Come back to this tab when you are done — we will notice automatically.',
    linkLabel: 'Open redemption page',
    waiting: 'Waiting for your Claude account to activate…',
    done: 'Subscription active.',
  },

  export: {
    title: 'Copy your ChatGPT memory',
    body: 'Open ChatGPT, paste the prompt below, and run it. Then copy ChatGPT’s whole reply and paste it into the box.',
    note: 'Your reply is measured on this computer and then discarded. It is never stored or sent to us.',
    placeholder: 'Paste ChatGPT’s reply here',
    submitLabel: 'Continue',
    copyPromptLabel: 'Copy prompt',
    empty: 'Paste ChatGPT’s reply before continuing.',
  },

  /*
   * The blinded phase.
   *
   * This screen is shown to EVERY participant, for the SAME fixed duration,
   * with the SAME words and the SAME animation, whatever their program does
   * underneath. No success toast, no error, no "almost done", nothing that
   * could vary. If you are tempted to add a detail here, check first whether it
   * could differ between participants; if it could, it does not belong.
   */
  configuring: {
    title: 'Configuring your setup',
    body: 'This takes about half a minute. You can leave this tab open and come back.',
    done: 'Setup complete.',
  },

  deletion: {
    title: 'Clear your ChatGPT memory',
    body: 'Open ChatGPT’s settings and clear your saved memories and chat history, following the instructions in the survey. Come back here afterwards.',
    beforeLabel: 'Memories found before',
    afterLabel: 'Memories found after',
    checkLabel: 'Check ChatGPT now',
    hint: 'Open ChatGPT’s memory settings in another tab, then press this button.',
  },

  endline: {
    title: 'One last check',
    body: 'Open Claude and ask it: “What do you remember about me?” Then come back and confirm.',
    confirmLabel: 'I asked Claude',
  },

  done: {
    title: 'You’re all set',
    body: 'Thanks — you can close this tab. The extension will keep running quietly in the background for the rest of the study.',
  },

  withdraw: {
    label: 'Withdraw from the study',
    confirm:
      'This deletes your data from our records and stops all recording. This cannot be undone. Withdraw?',
    done: 'You have withdrawn. Nothing further will be recorded, and your data has been deleted. You can now remove the extension from Chrome.',
  },

  errors: {
    // Deliberately generic. An error message that named the failing step could
    // differ between participants and leak which program they are running.
    generic: 'Something went wrong. Please try again in a moment.',
    offline: 'No connection. We will retry automatically.',
  },
} as const;
