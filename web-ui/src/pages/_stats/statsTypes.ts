export type Period = 'DAY' | 'MONTH' | 'YEAR';

export type SlowKickPair = {
  targetSite: string;
  sourceSite: string;
  count: number;
};

export type SlowKickRoute = SlowKickPair & {
  attempts: number;
  successful: number;
  otherFailures: number;
  legacyCount: number;
  lastKickUnix: number | null;
};

export type SlowKickStatsResponse = {
  enabled: boolean;
  error?: string;
  pairs: SlowKickPair[];
  routes?: SlowKickRoute[];
};

export type RaceDirEntry = {
  site: string;
  bytes: number;
  files: number;
  avgSpeedKBs?: number; // volume-weighted avg (0/undefined = no speed data)
  peakKBs?: number;
};

export type RaceSiteStats = {
  name: string;
  inBytes: number;
  outBytes: number;
  inFiles: number;
  outFiles: number;
  inAvgSpeedKBs?: number;
  outAvgSpeedKBs?: number;
  inPeakKBs?: number;
  outPeakKBs?: number;
  inBySite?: RaceDirEntry[];
  outBySite?: RaceDirEntry[];
};

export type RaceStatsResponse = {
  enabled: boolean;
  site: string;
  period: Period;
  sqlPeriod?: string;
  detailed: boolean;
  error?: string;
  sites?: RaceSiteStats[];
  totalBytes?: number;
  totalFiles?: number;
};

// Direction colours, matching the rest of the UI (purple = uploaded to the
// site / incoming, blue = downloaded from the site / outgoing) instead of the old
// red/green, which read as good/bad rather than two neutral directions.
export const IN_COLOR = UP_COLOR;    // incoming  (uploaded to site)    — purple
export const OUT_COLOR = DOWN_COLOR; // outgoing  (downloaded from site) — blue

// Median of the positive values — the reference for relative speed colouring, so
// extreme outliers don't squash the scale (same approach as the Races page).
export function median(values: number[]): number {
  const v = values.filter((x) => x > 0).sort((a, b) => a - b);
  if (!v.length) return 0;
  const mid = Math.floor(v.length / 2);
  return v.length % 2 ? v[mid] : (v[mid - 1] + v[mid]) / 2;
}

// Relative speed colour vs the median reference: fast (≥66 %) green, medium
// (≥33 %) amber, slow red — mirrors the Races page's legend.
const SPEED_GREEN = PALETTE.fast;
export function speedColor(kbs: number, med: number): string {
  if (med <= 0 || kbs <= 0) return SPEED_GREEN;
  const r = kbs / med;
  if (r >= 0.66) return SPEED_GREEN;
  if (r >= 0.33) return PALETTE.medium;
  return PALETTE.slow;
}

import type { SortDir, SortState } from '../_shared/sortA11y';
import { DOWN_COLOR, UP_COLOR } from '../_shared/directionColors';
import { PALETTE } from '../../components/palette';

export type { SortDir, SortState };

export function sortEntries(arr: RaceDirEntry[], sort: SortState): RaceDirEntry[] {
  const val = (e: RaceDirEntry): string | number =>
    sort.key === 'site' ? e.site.toLowerCase()
      : sort.key === 'files' ? e.files
      : sort.key === 'speed' ? (e.avgSpeedKBs || 0)
      : e.bytes;
  return [...arr].sort((a, b) => {
    const av = val(a), bv = val(b);
    const c = typeof av === 'string' && typeof bv === 'string' ? av.localeCompare(bv) : (av as number) - (bv as number);
    return sort.dir === 'asc' ? c : -c;
  });
}
