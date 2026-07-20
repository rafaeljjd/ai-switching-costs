// @ts-check
import tseslint from 'typescript-eslint';

/*
 * ============================================================================
 *  ENFORCEMENT LAYER 4 — module-boundary rule for the no-raw-text invariant
 * ============================================================================
 *
 *  The classifier and text-handling modules must be structurally unable to
 *  persist or transmit. This rule forbids them from importing the storage or
 *  network modules at all, so a well-meaning future edit cannot casually wire
 *  prompt text into chrome.storage or a fetch. It is a coarse guardrail, not a
 *  proof — the type system (telemetry.ts) and the runtime whitelist do the
 *  fine-grained work — but it catches the easy mistake at author time.
 */

export default tseslint.config(
  {
    ignores: [
      '**/dist/**',
      '**/node_modules/**',
      'shared/dist/**',
      'output/**',
      'source/**',
    ],
  },
  ...tseslint.configs.recommended,
  {
    files: [
      'extension/src/classifier/**/*.ts',
      'extension/src/offscreen/**/*.ts',
      'extension/src/common/export-metadata.ts',
    ],
    rules: {
      'no-restricted-imports': [
        'error',
        {
          patterns: [
            {
              group: [
                '**/background/state*',
                '**/background/sync*',
                '**/background/api-client*',
              ],
              message:
                'Text-handling modules must not import storage or network code. Prompt/export text is measured or classified here and discarded — it must never reach persistence or the wire. See telemetry.ts and docs/BLINDING.md.',
            },
          ],
        },
      ],
    },
  },
  {
    // Tests and scripts are exempt from the strictest rules.
    files: ['**/*.test.ts', '**/scripts/**', 'extension/scripts/**/*.mjs'],
    rules: {
      '@typescript-eslint/no-explicit-any': 'off',
      '@typescript-eslint/no-empty-function': 'off',
    },
  },
);
