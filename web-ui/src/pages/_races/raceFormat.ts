// Time and label formatting for the Races DB page.
import { formatDateTime, formatWhenMs } from '../_shared/format';

/** "3h 12m", "2d 4h", "45m", "30s". */
export function formatSpan(seconds: number): string {
  const s = Math.max(0, Math.floor(seconds));
  const d = Math.floor(s / 86400);
  const h = Math.floor((s % 86400) / 3600);
  const m = Math.floor((s % 3600) / 60);
  if (d > 0) return `${d}d ${h}h`;
  if (h > 0) return `${h}h ${m}m`;
  if (m > 0) return `${m}m ${s % 60}s`;
  return `${s}s`;
}

/** Full local date and time, for tooltips. */
export function formatFull(tsUnix?: number): string {
  if (!tsUnix) return '';
  return formatDateTime(tsUnix * 1000, true);
}

/** Clock time today, otherwise a short date with the time. */
export function formatWhen(tsUnix?: number): string {
  if (!tsUnix) return '—';
  return formatWhenMs(tsUnix * 1000, true);
}

/** "just now", "4 min ago", "3 h ago", then the date. */
export function formatAgo(tsUnix: number, nowMs: number): string {
  if (!tsUnix) return '—';
  const s = Math.max(0, Math.round(nowMs / 1000 - tsUnix));
  if (s < 60) return 'just now';
  if (s < 3600) return `${Math.floor(s / 60)} min ago`;
  if (s < 86400) return `${Math.floor(s / 3600)} h ago`;
  return formatWhen(tsUnix);
}

/** Offset from the start of a race, "+0:07" or "+1:02:15". */
export function formatOffset(seconds: number): string {
  const s = Math.max(0, Math.round(seconds));
  const h = Math.floor(s / 3600);
  const m = Math.floor((s % 3600) / 60);
  const sec = String(s % 60).padStart(2, '0');
  return h > 0 ? `+${h}:${String(m).padStart(2, '0')}:${sec}` : `+${m}:${sec}`;
}

/** Stable hue per section name, so a section keeps its colour everywhere. */
export function sectionHue(section: string): number {
  let h = 0;
  for (let i = 0; i < section.length; i++) h = (h * 31 + section.charCodeAt(i)) % 360;
  return h;
}
