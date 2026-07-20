/*
 * Generates docs/SELECTORS.md from the single source of truth (SELECTOR_KEYS
 * descriptions + the bundled fallback chains). Run after changing selectors so
 * the doc the team patches during the run never drifts from the code.
 *
 *   node --experimental-strip-types backend/src/scripts/gen-selector-doc.ts
 */

import { writeFileSync, mkdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { FALLBACK_CONFIG, SELECTOR_KEYS } from '@switching-costs/shared';

const here = dirname(fileURLToPath(import.meta.url));
const outPath = resolve(here, '..', '..', '..', 'docs', 'SELECTORS.md');

const platforms = ['claude', 'chatgpt'] as const;

let md = `# DOM selector inventory

Auto-generated from \`shared/src/config.ts\` by
\`backend/src/scripts/gen-selector-doc.ts\`. Do not edit by hand — regenerate.

Every selector the extension uses is listed here. All of them are
**hot-updatable**: they are served by the backend from
\`backend/config/remote-config.json\`, and the extension refreshes on a schedule.
When ChatGPT or Claude changes their DOM, edit that file and bump \`version\` —
no Chrome Web Store re-release.

Each key maps to an **ordered fallback chain**. The extension uses the first
selector that matches; a full miss emits a \`selector_miss\` error naming the key
(watch \`GET /admin/selector-misses\`).

> The chains below are the **bundled fallback** shipped in the extension. The
> **served** config is the source of truth during the run. Re-verify against the
> live sites before launch.

`;

for (const platform of platforms) {
  const keys = SELECTOR_KEYS[platform] as Record<string, string>;
  const chains = FALLBACK_CONFIG.selectors[platform] as Record<string, string[]>;
  const note =
    platform === 'chatgpt'
      ? '**Observation only.** None of these may be used to click, type, or submit — see the no-automation constraint.'
      : 'Used for observation and (memory-import only) automation.';

  md += `\n## ${platform}\n\n${note}\n\n`;
  md += '| key | purpose | fallback chain |\n|-----|---------|----------------|\n';
  for (const [key, description] of Object.entries(keys)) {
    const chain = (chains[key] ?? []).map((selector) => `\`${selector}\``).join('<br>');
    md += `| \`${key}\` | ${description} | ${chain} |\n`;
  }
}

md += `\n## Patching drift during the run\n
1. \`GET /admin/selector-misses?sinceHours=24\` — a spike on a key means that
   platform changed and logging is degrading now.
2. Edit that key's chain in \`backend/config/remote-config.json\`. Prepend the new
   selector; leave the old one as a backstop.
3. Bump \`version\`.
4. Save. The backend re-reads on mtime change; the extension picks it up on its
   next \`configRefreshMs\` poll. No restart, no redeploy.

A malformed edit is rejected and the previous good config keeps serving. A lower
\`version\` than the one being served is ignored (accidental revert protection).
`;

mkdirSync(dirname(outPath), { recursive: true });
writeFileSync(outPath, md, 'utf8');
console.log(`Wrote ${outPath}`);
