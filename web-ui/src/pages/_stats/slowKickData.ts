import { PALETTE } from '../../components/palette';
import type { SlowKickRoute, SlowKickStatsResponse, SortState } from './statsTypes';

// Kick rates from here on are coloured amber and red.
const RATE_MEDIUM = 0.02;
const RATE_HIGH = 0.1;
export const KICK_RATE_HINT = 'Kick rate = slow kicks / finished attempts. Compare the attempt counts before judging a route. Colour: one tone each below 2%, up to 10% and from 10%. Earlier reports have no attempt count, so they are in Slow kicks but not in the rate.';

const percent = new Intl.NumberFormat(undefined, { style: 'percent', maximumSignificantDigits: 3 });
export const formatPercent = (value: number) => percent.format(value);
export const plural = (n: number, word: string) => `${n.toLocaleString()} ${word}${n === 1 ? '' : 's'}`;

/** The routes of a response; an older server only sends the kick counts per pair. */
export function routesOf(data?: SlowKickStatsResponse): SlowKickRoute[] {
  if (!data) return [];
  return data.routes ?? data.pairs.map((pair) => ({
    ...pair, attempts: 0, successful: 0, otherFailures: 0, legacyCount: pair.count, lastKickUnix: null,
  }));
}

/** Slow kicks per finished attempt, null without recorded attempts. */
export function kickRate(row: Pick<SlowKickRoute, 'attempts' | 'count' | 'legacyCount'>): number | null {
  return row.attempts > 0 ? (row.count - row.legacyCount) / row.attempts : null;
}

export function kickRateColor(rate: number | null): string {
  if (rate === null) return 'var(--mantine-color-dimmed)';
  if (rate >= RATE_HIGH) return PALETTE.slow;
  return rate >= RATE_MEDIUM ? PALETTE.medium : PALETTE.fast;
}

export function sumRoutes(rows: SlowKickRoute[]) {
  const sum = { attempts: 0, successful: 0, count: 0, legacyCount: 0, otherFailures: 0 };
  for (const row of rows) {
    sum.attempts += row.attempts;
    sum.successful += row.successful;
    sum.count += row.count;
    sum.legacyCount += row.legacyCount;
    sum.otherFailures += row.otherFailures;
  }
  return sum;
}

export function kicksByTarget(rows: SlowKickRoute[]): Map<string, number> {
  const kicks = new Map<string, number>();
  for (const row of rows) kicks.set(row.targetSite, (kicks.get(row.targetSite) ?? 0) + row.count);
  return kicks;
}

function sortValue(row: SlowKickRoute, key: string): string | number | null {
  switch (key) {
    case 'source': return row.sourceSite;
    case 'target': return row.targetSite;
    case 'attempts': return row.attempts || null;
    case 'successful': return row.attempts ? row.successful : null;
    case 'count': return row.count;
    case 'other': return row.attempts ? row.otherFailures : null;
    case 'lastKick': return row.lastKickUnix;
    default: return kickRate(row);
  }
}

/** Sorted copy; routes without a value stay at the end in both directions. */
export function sortRoutes(rows: SlowKickRoute[], sort: SortState): SlowKickRoute[] {
  return [...rows].sort((a, b) => {
    const av = sortValue(a, sort.key), bv = sortValue(b, sort.key);
    let c = 0;
    if (av === null || bv === null) c = Number(av === null) - Number(bv === null);
    else {
      c = typeof av === 'string' && typeof bv === 'string' ? av.localeCompare(bv) : (av as number) - (bv as number);
      if (sort.dir === 'desc') c = -c;
    }
    return c || b.attempts - a.attempts || b.count - a.count
      || a.sourceSite.localeCompare(b.sourceSite) || a.targetSite.localeCompare(b.targetSite);
  });
}
