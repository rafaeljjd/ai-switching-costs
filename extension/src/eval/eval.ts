/*
 * ============================================================================
 *  EVAL MODE — validate the classifier before the main wave
 * ============================================================================
 *
 *  Research-team-only. Runs the SAME classifier code the extension runs, over a
 *  hand-labelled fixture, and reports per-class P/R/F1 and a confusion matrix.
 *  Two uses:
 *   - validate the fine-tuned model's behaviour, and
 *   - confirm the quantized ONNX artefact reproduces the confusion matrix that
 *     was measured offline in PyTorch (train/serve parity).
 *
 *  It never reads participant storage and writes nothing. The fixture is the
 *  team's own labelled data; it stays in the page and is discarded on reload.
 *
 *  Label-window reconstruction: for each row, the window is built from the GOLD
 *  labels of the preceding rows in the same session. In production the window
 *  is built from PREDICTED labels; using gold labels here matches how the
 *  training script builds windows. This asymmetry is deliberate and documented
 *  in docs/EVAL.md and in the classifier contract notes.
 */

import { ALL_LABELS, DEFAULT_LABEL_WINDOW, type TaskLabel } from '@switching-costs/shared';
import { PlaceholderClassifier } from '../classifier/placeholder.ts';
import type { Classifier } from '../classifier/types.ts';
import { computeEvalReport, reportToCsv, type EvalReport } from './metrics.ts';

interface FixtureRow {
  session: string;
  text: string;
  label: string;
}

const fileInput = document.getElementById('file') as HTMLInputElement;
const runButton = document.getElementById('run') as HTMLButtonElement;
const csvButton = document.getElementById('csv') as HTMLButtonElement;
const implSelect = document.getElementById('impl') as HTMLSelectElement;
const statusLine = document.getElementById('status') as HTMLParagraphElement;
const results = document.getElementById('results') as HTMLDivElement;

let rows: FixtureRow[] = [];
let lastReport: EvalReport | null = null;

function setStatus(message: string): void {
  statusLine.textContent = message;
}

fileInput.addEventListener('change', async () => {
  const file = fileInput.files?.[0];
  if (!file) return;
  const text = await file.text();
  rows = parseFixture(text);
  runButton.disabled = rows.length === 0;
  setStatus(`Loaded ${rows.length} labelled example(s) across ${new Set(rows.map((r) => r.session)).size} session(s).`);
});

function parseFixture(text: string): FixtureRow[] {
  const out: FixtureRow[] = [];
  for (const [i, line] of text.split(/\r?\n/).entries()) {
    const trimmed = line.trim();
    if (!trimmed) continue;
    try {
      const parsed = JSON.parse(trimmed) as Partial<FixtureRow>;
      if (typeof parsed.text === 'string' && typeof parsed.label === 'string') {
        out.push({ session: parsed.session ?? 'default', text: parsed.text, label: parsed.label });
      }
    } catch {
      setStatus(`Skipped malformed line ${i + 1}.`);
    }
  }
  return out;
}

async function buildClassifier(): Promise<Classifier> {
  if (implSelect.value === 'onnx') {
    // Dynamic import so the placeholder path never pulls in transformers.js.
    // assetBase is this page's own extension origin.
    const assetBase = new URL('.', location.href).href.replace(/[^/]*$/, '');
    const module = await import(chrome.runtime.getURL('onnx-backend.js'));
    const factory = module.createOnnxClassifier as (options: { assetBase: string; modelAssetPath: string }) => Classifier;
    return factory({ assetBase, modelAssetPath: 'models/task-classifier' });
  }
  return new PlaceholderClassifier();
}

runButton.addEventListener('click', async () => {
  runButton.disabled = true;
  csvButton.disabled = true;
  results.replaceChildren();
  setStatus('Initialising classifier…');

  let classifier: Classifier;
  try {
    classifier = await buildClassifier();
    await classifier.init();
  } catch (error) {
    setStatus(`Classifier failed to initialise: ${String(error).slice(0, 200)}`);
    runButton.disabled = false;
    return;
  }

  // Rolling window per session, built from GOLD labels (matches training).
  const windows = new Map<string, TaskLabel[]>();
  const pairs: Array<{ gold: string; predicted: string }> = [];

  for (const [i, row] of rows.entries()) {
    const window = windows.get(row.session) ?? [];
    const result = await classifier.classify(row.text, window, DEFAULT_LABEL_WINDOW);
    pairs.push({ gold: row.label, predicted: result.label });

    // Advance with the GOLD label, not the prediction — this is the eval/train
    // convention.
    window.push(row.label as TaskLabel);
    if (window.length > DEFAULT_LABEL_WINDOW) window.splice(0, window.length - DEFAULT_LABEL_WINDOW);
    windows.set(row.session, window);

    if (i % 50 === 0) setStatus(`Classifying… ${i + 1}/${rows.length}`);
  }

  classifier.dispose();

  // Include any gold labels not in the taxonomy, so a fixture using an
  // off-taxonomy label is visible rather than silently dropped.
  const labelSet = new Set<string>([...ALL_LABELS, ...rows.map((r) => r.label)]);
  lastReport = computeEvalReport([...labelSet], pairs);
  renderReport(lastReport);
  csvButton.disabled = false;
  runButton.disabled = false;
  setStatus(`Done. n=${lastReport.total}, accuracy=${(lastReport.accuracy * 100).toFixed(1)}%, macro-F1=${lastReport.macroF1.toFixed(3)}.`);
});

csvButton.addEventListener('click', () => {
  if (!lastReport) return;
  const blob = new Blob([reportToCsv(lastReport)], { type: 'text/csv' });
  const url = URL.createObjectURL(blob);
  const anchor = document.createElement('a');
  anchor.href = url;
  anchor.download = 'classifier-eval.csv';
  anchor.click();
  URL.revokeObjectURL(url);
});

function td(text: string | number, className = ''): HTMLTableCellElement {
  const cell = document.createElement('td');
  cell.textContent = String(text);
  if (className) cell.className = className;
  return cell;
}

function th(text: string): HTMLTableCellElement {
  const cell = document.createElement('th');
  cell.textContent = text;
  return cell;
}

function renderReport(report: EvalReport): void {
  results.replaceChildren();

  const summary = document.createElement('div');
  summary.className = 'card';
  summary.innerHTML = `
    <h2>Summary</h2>
    <p class="muted">n = ${report.total} · accuracy = ${(report.accuracy * 100).toFixed(1)}%
      · macro-F1 = ${report.macroF1.toFixed(3)} · weighted-F1 = ${report.weightedF1.toFixed(3)}</p>`;
  results.append(summary);

  // Per-class metrics.
  const perClassCard = document.createElement('div');
  perClassCard.className = 'card';
  perClassCard.append(Object.assign(document.createElement('h2'), { textContent: 'Per-class metrics' }));
  const table = document.createElement('table');
  const head = document.createElement('tr');
  ['label', 'support', 'precision', 'recall', 'F1'].forEach((h) => head.append(th(h)));
  table.append(head);
  for (const metric of report.perClass) {
    if (metric.support === 0 && metric.predicted === 0) continue; // omit untouched labels
    const tr = document.createElement('tr');
    tr.append(
      td(metric.label),
      td(metric.support),
      td(metric.precision.toFixed(3)),
      td(metric.recall.toFixed(3)),
      td(metric.f1.toFixed(3)),
    );
    table.append(tr);
  }
  perClassCard.append(table);
  results.append(perClassCard);

  // Confusion matrix.
  const matrixCard = document.createElement('div');
  matrixCard.className = 'card';
  matrixCard.append(Object.assign(document.createElement('h2'), { textContent: 'Confusion matrix (rows = gold, cols = predicted)' }));
  const scroll = document.createElement('div');
  scroll.style.overflowX = 'auto';
  const matrixTable = document.createElement('table');
  matrixTable.className = 'matrix';

  // Only show labels that appear as gold or prediction, to keep it readable.
  const active = report.labels
    .map((label, i) => ({ label, i }))
    .filter(({ i }) => {
      const rowSum = (report.matrix[i] as number[]).reduce((a, b) => a + b, 0);
      let colSum = 0;
      for (let g = 0; g < report.labels.length; g += 1) colSum += (report.matrix[g] as number[])[i] ?? 0;
      return rowSum > 0 || colSum > 0;
    });

  const headerRow = document.createElement('tr');
  headerRow.append(th('gold \\ pred'));
  active.forEach(({ label }) => headerRow.append(th(label)));
  matrixTable.append(headerRow);

  for (const { label, i } of active) {
    const tr = document.createElement('tr');
    tr.append(th(label));
    for (const { i: j } of active) {
      const value = (report.matrix[i] as number[])[j] ?? 0;
      tr.append(td(value, i === j && value > 0 ? 'diag' : ''));
    }
    matrixTable.append(tr);
  }
  scroll.append(matrixTable);
  matrixCard.append(scroll);
  results.append(matrixCard);
}
