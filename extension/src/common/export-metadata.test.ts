import { describe, expect, it } from 'vitest';
import { computeExportMetadata } from './export-metadata.ts';

describe('export metadata', () => {
  it('counts items and detects categories from a well-formed export', () => {
    const text = `## IDENTITY
- works in academic research
- based in a large European city

## PROJECTS
- writing a paper on switching costs
- maintaining a data pipeline
- reviewing for a conference

## PREFERENCES
- prefers concise answers`;

    const metadata = computeExportMetadata(text, 1000);
    expect(metadata.itemCount).toBe(6);
    expect(metadata.categoriesPresent.sort()).toEqual(['identity', 'preferences', 'projects']);
    expect(metadata.itemsByCategory).toMatchObject({ identity: 2, projects: 3, preferences: 1 });
    expect(metadata.wordCount).toBeGreaterThan(20);
  });

  it('tolerates bold headings and colons, not just markdown hashes', () => {
    const text = `**Identity:**
- a
- b
Career:
- c`;
    const metadata = computeExportMetadata(text, 1);
    expect(metadata.categoriesPresent.sort()).toEqual(['career', 'identity']);
    expect(metadata.itemCount).toBe(3);
  });

  it('does not undercount a prose export with no bullets', () => {
    // A participant with lots of memory whose export came back as prose must
    // not be scored as zero-intensity.
    const text = `I remember that you work in research.
You are writing a paper.
You prefer short answers.`;
    const metadata = computeExportMetadata(text, 1);
    expect(metadata.itemCount).toBeGreaterThanOrEqual(3);
  });

  it('keeps only counts — no substring of the input survives', () => {
    const secret = 'my-employer-is-acme-corporation';
    const metadata = computeExportMetadata(`## CAREER\n- ${secret}`, 1);
    expect(JSON.stringify(metadata)).not.toContain('acme');
  });

  it('produces a metadata object that the telemetry schema accepts', async () => {
    const { exportMetadataSchema } = await import('@switching-costs/shared');
    const metadata = computeExportMetadata('## IDENTITY\n- a\n- b', 5);
    expect(() => exportMetadataSchema.parse(metadata)).not.toThrow();
  });
});
