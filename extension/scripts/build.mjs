#!/usr/bin/env node
/*
 * Extension build.
 *
 * Plain esbuild rather than a framework plugin: MV3 has hard constraints
 * (service worker as a module, content scripts as IIFEs, no remote code at
 * all) and this build is small enough that expressing them directly is clearer
 * — and less likely to break when a plugin chases a Vite major.
 *
 *   npm run dev          watch, backend at http://localhost:8787
 *   npm run build        one-shot dev build
 *   npm run build:prod   minified, refuses to build unless the taxonomy is locked
 */

import { build, context } from 'esbuild';
import { cp, mkdir, readFile, rm, writeFile } from 'node:fs/promises';
import { existsSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const srcDir = join(root, 'src');
const outDir = join(root, 'dist');

const watch = process.argv.includes('--watch');
const prod = process.argv.includes('--prod');

const backendOrigin = process.env.BACKEND_ORIGIN ?? (prod ? '' : 'http://localhost:8787');
if (prod && !backendOrigin) {
  console.error('BACKEND_ORIGIN must be set for a production build.');
  process.exit(1);
}

/* -- Release gate ---------------------------------------------------------- */

// The taxonomy is locked before data collection and can never be revised
// afterwards, because no prompt text is stored. Shipping a production build on
// a provisional taxonomy would silently freeze a placeholder into the study's
// only measurement of task type. Dev builds are unaffected.
if (prod) {
  const taxonomySource = await readFile(join(root, '..', 'shared', 'src', 'taxonomy.ts'), 'utf8');
  if (/TAXONOMY_LOCKED\s*=\s*false/.test(taxonomySource)) {
    console.error('\nRefusing to build for production: the task taxonomy is not locked.');
    console.error('  Fill in TASK_LABELS, bump TAXONOMY_VERSION, set TAXONOMY_LOCKED = true');
    console.error('  in shared/src/taxonomy.ts — then rebuild.\n');
    process.exit(1);
  }
}

/* -- Entry points ---------------------------------------------------------- */

const entries = [
  // MV3 service worker: ES module.
  { in: join(srcDir, 'background/index.ts'), out: 'background', format: 'esm' },

  // Content scripts CANNOT be modules. IIFE, one per platform.
  { in: join(srcDir, 'content/claude.ts'), out: 'content-claude', format: 'iife' },
  { in: join(srcDir, 'content/chatgpt.ts'), out: 'content-chatgpt', format: 'iife' },

  // Offscreen document + the worker it hosts.
  { in: join(srcDir, 'offscreen/offscreen.ts'), out: 'offscreen', format: 'esm' },
  { in: join(srcDir, 'offscreen/worker.ts'), out: 'worker', format: 'esm' },

  // The ONNX backend is a SEPARATE bundle, dynamically imported by the worker
  // only when the config selects the real classifier. Keeping transformers.js
  // out of the worker's static graph means a pilot build works — and keeps
  // working — even if the ONNX bundle fails to build.
  { in: join(srcDir, 'classifier/onnx-backend.ts'), out: 'onnx-backend', format: 'esm' },

  // UI surfaces.
  { in: join(srcDir, 'onboarding/onboarding.ts'), out: 'onboarding', format: 'esm' },
  { in: join(srcDir, 'popup/popup.ts'), out: 'popup', format: 'esm' },
  { in: join(srcDir, 'eval/eval.ts'), out: 'eval', format: 'esm' },
];

const shared = {
  bundle: true,
  platform: 'browser',
  target: ['chrome120'],
  minify: prod,
  sourcemap: prod ? false : 'inline',
  logLevel: 'info',
  define: {
    __BACKEND_ORIGIN__: JSON.stringify(backendOrigin),
    __BUILD_MODE__: JSON.stringify(prod ? 'production' : 'development'),
  },
};

/* -- Static assets --------------------------------------------------------- */

async function copyStatic() {
  const manifestTemplate = JSON.parse(await readFile(join(srcDir, 'manifest.json'), 'utf8'));
  const pkg = JSON.parse(await readFile(join(root, 'package.json'), 'utf8'));

  manifestTemplate.version = pkg.version;
  manifestTemplate.host_permissions = [
    ...manifestTemplate.host_permissions.filter((p) => p !== '__BACKEND_ORIGIN__/*'),
    ...(backendOrigin ? [`${backendOrigin}/*`] : []),
  ];

  await writeFile(join(outDir, 'manifest.json'), `${JSON.stringify(manifestTemplate, null, 2)}\n`);

  for (const file of [
    'offscreen/offscreen.html',
    'onboarding/onboarding.html',
    'popup/popup.html',
    'eval/eval.html',
    'ui/study.css',
  ]) {
    await cp(join(srcDir, file), join(outDir, file.split('/').pop()));
  }

  if (existsSync(join(root, 'assets'))) {
    await cp(join(root, 'assets'), outDir, { recursive: true });
  }
}

/* -- Run ------------------------------------------------------------------- */

await rm(outDir, { recursive: true, force: true });
await mkdir(outDir, { recursive: true });

const configs = entries.map((entry) => ({
  ...shared,
  entryPoints: [entry.in],
  outfile: join(outDir, `${entry.out}.js`),
  format: entry.format,
}));

if (watch) {
  const contexts = await Promise.all(configs.map((config) => context(config)));
  await Promise.all(contexts.map((ctx) => ctx.watch()));
  await copyStatic();
  console.log(`\nWatching. Load unpacked from ${outDir}`);
  console.log(`Backend: ${backendOrigin}\n`);
} else {
  await Promise.all(configs.map((config) => build(config)));
  await copyStatic();
  console.log(`\nBuilt ${prod ? 'production' : 'development'} extension to ${outDir}`);
  console.log(`Backend: ${backendOrigin || '(unset)'}\n`);
  if (!existsSync(join(outDir, 'ort'))) {
    // Only matters once the real classifier is switched on; the placeholder
    // never touches onnxruntime.
    console.log('Note: dist/ort/ is absent. Required only for classifierImpl="onnx".');
    console.log('      See docs/EVAL.md, "Dropping in the fine-tuned model".\n');
  }
}
