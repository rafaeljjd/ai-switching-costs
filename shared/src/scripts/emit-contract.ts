/*
 * Writes the machine-readable classifier input-format contract to
 * shared/dist/classifier-contract.json.
 *
 * The offline fine-tuning script (see the fine-tuning protocol, step 4) reads
 * this file and asserts its Python reimplementation of formatClassifierInput
 * reproduces every golden example byte-for-byte. That assertion is the only
 * thing standing between the study and silent train/serve skew, which cannot
 * be detected or repaired after the fact because no prompt text is stored.
 *
 *   npm run emit:contract
 */

import { writeFileSync, mkdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describeContract, formatClassifierInput, GOLDEN_EXAMPLES } from '../classifier-contract.js';

const here = dirname(fileURLToPath(import.meta.url));
const outPath = resolve(here, '..', 'classifier-contract.json');

// Self-check before emitting: the golden examples must match what the live
// function produces. If this fails, the contract file would be a lie.
for (const example of GOLDEN_EXAMPLES) {
  const actual = formatClassifierInput(example.promptText, example.labelWindow, example.windowSize);
  if (actual !== example.expected) {
    console.error('Golden example mismatch — refusing to emit contract.');
    console.error(`  expected: ${JSON.stringify(example.expected)}`);
    console.error(`  actual:   ${JSON.stringify(actual)}`);
    process.exit(1);
  }
}

mkdirSync(dirname(outPath), { recursive: true });
writeFileSync(outPath, `${JSON.stringify(describeContract(), null, 2)}\n`, 'utf8');

console.log(`Wrote classifier contract to ${outPath}`);
console.log(`  contractVersion: ${describeContract().contractVersion}`);
console.log(`  taxonomyVersion: ${describeContract().taxonomyVersion}`);
console.log(`  labels:          ${describeContract().labels.length}`);
