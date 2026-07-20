import { describe, expect, it } from 'vitest';
import { computeEvalReport, reportToCsv } from './metrics.ts';

describe('eval metrics', () => {
  it('computes per-class precision/recall/F1 and a confusion matrix', () => {
    const labels = ['a', 'b'];
    // gold: a a a b  ; pred: a a b b  -> a: TP2 FN1, b: TP1 FP1
    const pairs = [
      { gold: 'a', predicted: 'a' },
      { gold: 'a', predicted: 'a' },
      { gold: 'a', predicted: 'b' },
      { gold: 'b', predicted: 'b' },
    ];
    const report = computeEvalReport(labels, pairs);

    expect(report.accuracy).toBeCloseTo(0.75);
    const a = report.perClass.find((m) => m.label === 'a')!;
    const b = report.perClass.find((m) => m.label === 'b')!;

    expect(a.precision).toBeCloseTo(1); // 2/2 predicted-a were a
    expect(a.recall).toBeCloseTo(2 / 3); // 2/3 golds-a recovered
    expect(b.precision).toBeCloseTo(0.5); // 1/2 predicted-b were b
    expect(b.recall).toBeCloseTo(1);

    // matrix[gold][pred]
    expect(report.matrix).toEqual([
      [2, 1],
      [0, 1],
    ]);
  });

  it('does not reward a degenerate constant classifier with a high macro-F1', () => {
    // Always predicts "a". Aggregate accuracy looks okay-ish; macro-F1 must not.
    const labels = ['a', 'b', 'c'];
    const pairs = [
      { gold: 'a', predicted: 'a' },
      { gold: 'b', predicted: 'a' },
      { gold: 'c', predicted: 'a' },
      { gold: 'a', predicted: 'a' },
    ];
    const report = computeEvalReport(labels, pairs);
    // b and c have zero F1; macro averages them in, exposing the failure.
    expect(report.macroF1).toBeLessThan(0.35);
  });

  it('scores an off-taxonomy prediction as a miss rather than crashing', () => {
    const report = computeEvalReport(['a', 'b'], [{ gold: 'a', predicted: 'uncertain' }]);
    expect(report.accuracy).toBe(0);
    expect(report.total).toBe(1);
  });

  it('emits a CSV with per-class rows and a labelled matrix', () => {
    const csv = reportToCsv(computeEvalReport(['a', 'b'], [{ gold: 'a', predicted: 'a' }]));
    expect(csv).toContain('label,support,predicted,true_positive,precision,recall,f1');
    expect(csv).toContain('confusion matrix');
  });
});
