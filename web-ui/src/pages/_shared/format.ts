import { PALETTE } from '../../components/palette';

// Shared formatting helpers for the statistics pages.
// Consolidated from per-page duplicates (Info, Statistics, SpreadJobs, …).

const BYTE_UNITS = ['B', 'KB', 'MB', 'GB', 'TB', 'PB', 'EB'];

/** True for a reported finite number, including 0; missing/invalid values are unavailable. */
export const isAvailableNumber = (value: unknown): value is number =>
  typeof value === 'number' && Number.isFinite(value);

/**
 * Human-readable byte size (binary 1024 steps).
 * `zeroLabel` lets callers pick how empty values render ('0 B' vs '—').
 */
export function formatBytes(bytes?: number, zeroLabel = '0 B'): string {
  if (!bytes || bytes <= 0) return zeroLabel;
  const i = Math.min(Math.floor(Math.log(bytes) / Math.log(1024)), BYTE_UNITS.length - 1);
  return `${(bytes / Math.pow(1024, i)).toFixed(2)} ${BYTE_UNITS[i]}`;
}

/** Compact duration from seconds: "45s", "12m 5s", "3h 20m". */
export function formatDuration(seconds: number): string {
  if (seconds < 60) return `${seconds}s`;
  const mins = Math.floor(seconds / 60);
  const secs = seconds % 60;
  if (mins < 60) return `${mins}m ${secs}s`;
  const hrs = Math.floor(mins / 60);
  const remMins = mins % 60;
  return `${hrs}h ${remMins}m`;
}

// --- Clock and dates ---------------------------------------------------------
// One clock on every statistics page: always 24 h, with the browser's own words for
// months and weekdays. The pages mixed 12 h and 24 h before, and numeric with
// written months.
const CLOCK: Intl.DateTimeFormatOptions = { hour: '2-digit', minute: '2-digit', hourCycle: 'h23' };

/** Clock time, always 24 h: "07:05", with seconds "07:05:09". */
export function formatClock(ms: number, seconds = false): string {
  return new Date(ms).toLocaleTimeString(undefined, seconds ? { ...CLOCK, second: '2-digit' } : CLOCK);
}

/** Short date, with the year only when it is not this one: "29 Nov", "29 Nov 2025". */
export function formatShortDate(ms: number, now = Date.now()): string {
  const d = new Date(ms);
  return d.toLocaleDateString(undefined, d.getFullYear() === new Date(now).getFullYear()
    ? { day: '2-digit', month: 'short' }
    : { day: '2-digit', month: 'short', year: 'numeric' });
}

/** The clock time today, otherwise the short date with it: "07:05", "28 Nov 07:05". */
export function formatWhenMs(ms: number, seconds = false, now = Date.now()): string {
  const clock = formatClock(ms, seconds);
  return new Date(ms).toDateString() === new Date(now).toDateString() ? clock : `${formatShortDate(ms, now)} ${clock}`;
}

/** Date with year and time, for tooltips and "since": "26 Nov 2026, 02:34". */
export function formatDateTime(ms: number, seconds = false): string {
  const date = new Date(ms).toLocaleDateString(undefined, { day: '2-digit', month: 'short', year: 'numeric' });
  return `${date}, ${formatClock(ms, seconds)}`;
}

/** Transfer speed from KB/s: "850 KB/s", "2.3 MB/s"; empty string for 0/unknown. */
export function formatSpeed(kbs?: number): string {
  const v = kbs || 0;
  if (v <= 0) return '';
  if (v >= 1024) return `${(v / 1024).toFixed(1)} MB/s`;
  return `${Math.round(v)} KB/s`;
}

/**
 * Colour + label for an in/out ratio (leech-green < 0.8, neutral ≤ 1.2,
 * orange < 2.0, red beyond; '—' when idle, '∞' when upload-only).
 */
/** Explains the colours of `getRatioMeta` (shown in the stats pages' info hints). */
// Worded for every theme: Dark and Light show the ranges in greys, not hues.
export const RATIO_LEGEND = 'Ratio colour: one tone each below 0.8, 0.8–1.2 (neutral), up to 2 and from 2; in Graphite and Vision green, grey, orange and red.';

export function getRatioMeta(inBytes: number, outBytes: number): { color: string; label: string } {
  if (inBytes === 0 && outBytes === 0) return { color: 'var(--mantine-color-dimmed)', label: '—' };
  const ratio = outBytes > 0 ? inBytes / outBytes : (inBytes > 0 ? Infinity : 0);
  if (!isFinite(ratio)) return { color: 'var(--mantine-color-dimmed)', label: '∞' };
  const label = ratio.toFixed(2);
  if (ratio < 0.8) return { color: PALETTE.ratioGood, label };
  if (ratio <= 1.2) return { color: PALETTE.ratioEven, label };
  if (ratio < 2.0) return { color: PALETTE.ratioMid, label };
  return { color: PALETTE.ratioBad, label };
}
