/*
 * ============================================================================
 *  EXPORT METADATA — measure, then discard
 * ============================================================================
 *
 *  This module is the boundary where the memory-export text stops existing.
 *  It takes a string and returns counts. It has no storage import, no network
 *  import, and no way to retain what it was given.
 *
 *  The metadata is the treatment-intensity measure: how much memory a
 *  participant actually had to move. Item counts and category coverage are the
 *  study variables; the words are not, and are never kept.
 */

import { MEMORY_CATEGORIES, type ExportMetadata, type MemoryCategory } from '@switching-costs/shared';

/** Lines that look like list items in the categorised export. */
const BULLET = /^\s*(?:[-*•]|\d+[.)])\s+\S/;

/**
 * Heading lines. Tolerant on purpose: ChatGPT will not reproduce the requested
 * format exactly every time, and the study cannot afford to score a real export
 * as empty because the model emitted "**Identity:**" instead of "## IDENTITY".
 */
// Tolerant of "## IDENTITY", "**Identity:**", "Career:", "Identity" — markdown
// decoration (hashes, asterisks, colon) may appear before and/or after the word
// in any order. The captured word is then matched against the known categories.
const HEADING = /^\s*#{0,6}\s*\*{0,2}\s*([A-Za-z][A-Za-z /&-]{1,40}?)\s*[:*]{0,4}\s*$/;

function matchCategory(headingText: string): MemoryCategory | null {
  const normalized = headingText.trim().toLowerCase();
  for (const category of MEMORY_CATEGORIES) {
    if (normalized === category || normalized.startsWith(category)) return category;
  }
  return null;
}

function countWords(text: string): number {
  const trimmed = text.trim();
  return trimmed === '' ? 0 : trimmed.split(/\s+/).length;
}

/**
 * Compute coarse metadata from the pasted export.
 *
 * Returns counts only. The caller must drop its reference to `text`
 * immediately after this returns (and after handing it to the import
 * mechanism, where the program calls for one).
 */
export function computeExportMetadata(text: string, capturedAt: number): ExportMetadata {
  const lines = text.split(/\r?\n/);

  const itemsByCategory: Partial<Record<MemoryCategory, number>> = {};
  let current: MemoryCategory | null = null;
  let itemCount = 0;

  for (const line of lines) {
    const heading = HEADING.exec(line);
    if (heading?.[1]) {
      const category = matchCategory(heading[1]);
      // An unrecognised heading ends the current section rather than silently
      // attributing its items to the previous category.
      current = category;
      if (category && itemsByCategory[category] === undefined) itemsByCategory[category] = 0;
      continue;
    }

    if (BULLET.test(line)) {
      itemCount += 1;
      if (current) itemsByCategory[current] = (itemsByCategory[current] ?? 0) + 1;
    }
  }

  // Some replies come back as prose with no bullets at all. Counting those as
  // zero items would understate treatment intensity for exactly the
  // participants who had the most memory, so fall back to non-empty,
  // non-heading lines.
  if (itemCount === 0) {
    itemCount = lines.filter((line) => line.trim().length > 0 && !HEADING.test(line)).length;
  }

  const categoriesPresent = MEMORY_CATEGORIES.filter((category) => (itemsByCategory[category] ?? 0) > 0);

  return {
    itemCount,
    wordCount: countWords(text),
    charCount: text.length,
    categoriesPresent: [...categoriesPresent],
    itemsByCategory: Object.fromEntries(
      categoriesPresent.map((category) => [category, itemsByCategory[category] ?? 0]),
    ) as Record<MemoryCategory, number>,
    capturedAt,
  };
}
