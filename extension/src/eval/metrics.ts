/*
 * ============================================================================
 *  EVAL METRICS — per-class P/R/F1 + confusion matrix
 * ============================================================================
 *
 *  Pure functions, no DOM, no classifier — so they are unit-testable and the
 *  numbers the team reports are the numbers a test pins. Aggregate accuracy
 *  hides per-category failure; if the routing story leans on a category the
 *  classifier is weak on, the team must see that here, before the main wave.
 *
 *  Labels are compared over the fixed taxonomy plus the reserved labels, so a
 *  model that emits `uncertain` is scored honestly (as a miss against the gold
 *  category) rather than crashing the matrix.
 */

export interface PerClassMetric {
  label: string;
  support: number; // gold instances of this class
  predicted: number; // times predicted
  truePositive: number;
  precision: number;
  recall: number;
  f1: number;
}

export interface EvalReport {
  labels: string[];
  /** matrix[goldIndex][predIndex] = count */
  matrix: number[][];
  perClass: PerClassMetric[];
  accuracy: number;
  macroF1: number;
  weightedF1: number;
  total: number;
}

function safeDiv(numerator: number, denominator: number): number {
  return denominator === 0 ? 0 : numerator / denominator;
}

/**
 * @param labels     ordered label set (rows/cols of the matrix)
 * @param pairs      { gold, predicted } for every scored example
 */
export function computeEvalReport(
  labels: readonly string[],
  pairs: ReadonlyArray<{ gold: string; predicted: string }>,
): EvalReport {
  const index = new Map(labels.map((label, i) => [label, i]));
  const size = labels.length;
  const matrix: number[][] = Array.from({ length: size }, () => Array<number>(size).fill(0));

  let correct = 0;
  let scored = 0;

  for (const { gold, predicted } of pairs) {
    const goldIndex = index.get(gold);
    const predIndex = index.get(predicted);
    // Skip a gold label outside the provided set (e.g. a fixture typo); do not
    // silently fold it into another class.
    if (goldIndex === undefined) continue;
    scored += 1;
    // An off-set prediction still counts as a miss for this gold class.
    if (predIndex !== undefined) {
      const row = matrix[goldIndex] as number[];
      row[predIndex] = (row[predIndex] ?? 0) + 1;
      if (goldIndex === predIndex) correct += 1;
    }
  }

  const perClass: PerClassMetric[] = labels.map((label, i) => {
    const row = matrix[i] as number[];
    const truePositive = row[i] ?? 0;
    const support = row.reduce((sum, value) => sum + value, 0);
    let predicted = 0;
    for (let g = 0; g < size; g += 1) predicted += (matrix[g] as number[])[i] ?? 0;

    const precision = safeDiv(truePositive, predicted);
    const recall = safeDiv(truePositive, support);
    const f1 = safeDiv(2 * precision * recall, precision + recall);
    return { label, support, predicted, truePositive, precision, recall, f1 };
  });

  const macroF1 = safeDiv(
    perClass.reduce((sum, metric) => sum + metric.f1, 0),
    perClass.length,
  );
  const weightedF1 = safeDiv(
    perClass.reduce((sum, metric) => sum + metric.f1 * metric.support, 0),
    perClass.reduce((sum, metric) => sum + metric.support, 0),
  );

  return {
    labels: [...labels],
    matrix,
    perClass,
    accuracy: safeDiv(correct, scored),
    macroF1,
    weightedF1,
    total: scored,
  };
}

export function reportToCsv(report: EvalReport): string {
  const lines: string[] = [];
  lines.push('# per-class metrics');
  lines.push('label,support,predicted,true_positive,precision,recall,f1');
  for (const metric of report.perClass) {
    lines.push(
      [
        metric.label,
        metric.support,
        metric.predicted,
        metric.truePositive,
        metric.precision.toFixed(4),
        metric.recall.toFixed(4),
        metric.f1.toFixed(4),
      ].join(','),
    );
  }
  lines.push('');
  lines.push(`# overall,accuracy=${report.accuracy.toFixed(4)},macroF1=${report.macroF1.toFixed(4)},weightedF1=${report.weightedF1.toFixed(4)},n=${report.total}`);
  lines.push('');
  lines.push('# confusion matrix (rows=gold, cols=predicted)');
  lines.push(['gold\\pred', ...report.labels].join(','));
  report.matrix.forEach((row, i) => {
    lines.push([report.labels[i], ...row].join(','));
  });
  return `${lines.join('\n')}\n`;
}
