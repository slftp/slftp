import type { RaceLine } from '../_shared/raceLines';
import type { SortState } from '../_shared/sortA11y';
import { aggSpeed, isReliableSpeed, matchesSpeed, median, speedSample, type SpeedSample } from './raceSpeed';
import { splitSections, type ListFilters, type ReleaseSummary, type TransferFilters } from './raceTypes';

const trim = (v?: string) => (v || '').trim();

function topBy<T>(items: T[], keyOf: (item: T) => string): { key: string; count: number } {
  const counts = new Map<string, number>();
  for (const item of items) {
    const k = keyOf(item);
    if (k) counts.set(k, (counts.get(k) || 0) + 1);
  }
  let key = '';
  let count = 0;
  for (const [k, c] of counts) if (c > count) { key = k; count = c; }
  return { key, count };
}

// --- Release list -------------------------------------------------------------

/** Figures over the loaded releases of the chosen period. */
export function periodKpis(releases: ReleaseSummary[]) {
  let volume = 0;
  let weightedBytes = 0;
  let weightedSecs = 0;
  for (const r of releases) {
    volume += r.TotalSizeBytes;
    if (r.AvgSpeedKBs > 0 && r.TotalSizeBytes > 0) {
      weightedBytes += r.TotalSizeBytes;
      weightedSecs += r.TotalSizeBytes / (r.AvgSpeedKBs * 1024);
    }
  }
  const top = topBy(releases.flatMap((r) => splitSections(r.Section)), (s) => s);
  return {
    releases: releases.length,
    volume,
    avgSpeed: weightedSecs > 0 ? weightedBytes / weightedSecs / 1024 : 0,
    topSection: top.key,
    topSectionCount: top.count,
  };
}

export const releaseDuration = (r: ReleaseSummary) => Math.max(0, r.LatestTsUnix - r.EarliestTsUnix);

/** Size, count and speed filters on the loaded releases (sections and search run on the server). */
export function filterReleases(list: ReleaseSummary[], f: ListFilters, speedReference: number): ReleaseSummary[] {
  return list.filter((r) => (
    (f.minSizeBytes <= 0 || r.TotalSizeBytes >= f.minSizeBytes)
    && (f.minTransfers <= 0 || r.TransferCount >= f.minTransfers)
    && matchesSpeed(r.AvgSpeedKBs, f.speed, speedReference)
  ));
}

function compare(a: string | number, b: string | number, dir: SortState['dir']): number {
  const c = typeof a === 'string' && typeof b === 'string' ? a.localeCompare(b) : (a < b ? -1 : a > b ? 1 : 0);
  return dir === 'asc' ? c : -c;
}

export function sortReleases(list: ReleaseSummary[], sort: SortState): ReleaseSummary[] {
  const value = (r: ReleaseSummary): string | number => {
    switch (sort.key) {
      case 'release': return r.Release.toLowerCase();
      case 'section': return r.Section.toLowerCase();
      case 'duration': return releaseDuration(r);
      case 'transfers': return r.TransferCount;
      case 'size': return r.TotalSizeBytes;
      case 'speed': return r.AvgSpeedKBs;
      // The server's own page order, so loading older pages only appends.
      case 'activity': return r.LatestTsUnix;
      default: return r.EarliestTsUnix;
    }
  };
  return [...list].sort((a, b) => compare(value(a), value(b), sort.dir));
}

// --- Recent activity ----------------------------------------------------------

// Smallest window from 15 min up to 24 h that holds ACTIVITY_TARGET transfers:
// busy periods show a fresh short window, quiet ones widen until the number
// still says something. `idle` flags no transfer within the last hour.
const ACTIVITY_WINDOWS = [
  { secs: 900, label: '15 min' }, { secs: 1800, label: '30 min' }, { secs: 3600, label: '1 h' },
  { secs: 10800, label: '3 h' }, { secs: 21600, label: '6 h' }, { secs: 43200, label: '12 h' }, { secs: 86400, label: '24 h' },
];
const ACTIVITY_TARGET = 200;

export function activitySummary(lines: RaceLine[], nowMs: number) {
  const now = Math.floor(nowMs / 1000);
  const within = (secs: number) => lines.filter((r) => (r.TsUnix || 0) >= now - secs).length;
  let label = ACTIVITY_WINDOWS[0].label;
  let count = 0;
  for (const w of ACTIVITY_WINDOWS) {
    label = w.label;
    count = within(w.secs);
    if (count >= ACTIVITY_TARGET) break;
  }
  let oldest = Infinity;
  let newest = 0;
  for (const r of lines) {
    const t = r.TsUnix || 0;
    if (t) { oldest = Math.min(oldest, t); newest = Math.max(newest, t); }
  }
  return {
    label,
    count,
    // Every loaded line falls into the window: the true count may be higher.
    atLeast: count >= lines.length && lines.length > 0,
    idle: within(3600) === 0,
    span: Number.isFinite(oldest) ? newest - oldest : 0,
    lastTs: newest,
  };
}

// --- One release ----------------------------------------------------------------

/** Speed reference of a transfer set: the median of the transfers with a usable speed. */
export const transferSpeedReference = (lines: RaceLine[]) =>
  median(lines.filter((l) => isReliableSpeed(l.SizeBytes)).map((l) => l.SpeedKBs || 0));

export function filterTransfers(lines: RaceLine[], f: TransferFilters, query: string, reference: number): RaceLine[] {
  const src = new Set(f.src);
  const dst = new Set(f.dst);
  const q = query.trim().toLowerCase();
  return lines.filter((l) => {
    if (src.size && !src.has(trim(l.SrcSite))) return false;
    if (dst.size && !dst.has(trim(l.DstSite))) return false;
    if (f.speed !== 'all' && !(isReliableSpeed(l.SizeBytes) && matchesSpeed(l.SpeedKBs || 0, f.speed, reference))) return false;
    if (!q) return true;
    return [l.FileName, l.SrcSite, l.DstSite].some((v) => (v || '').toLowerCase().includes(q));
  });
}

export function sortTransfers(lines: RaceLine[], sort: SortState): RaceLine[] {
  const value = (l: RaceLine): string | number => {
    switch (sort.key) {
      case 'src': return trim(l.SrcSite).toLowerCase();
      case 'dst': return trim(l.DstSite).toLowerCase();
      case 'file': return (l.FileName || '').toLowerCase();
      case 'size': return l.SizeBytes || 0;
      case 'speed': return isReliableSpeed(l.SizeBytes) ? l.SpeedKBs || 0 : 0;
      default: return l.TsUnix || 0;
    }
  };
  return [...lines].sort((a, b) => compare(value(a), value(b), sort.dir));
}

/** Header figures of the open release over the given (filtered) transfers. */
export function releaseHero(lines: RaceLine[]) {
  let volume = 0;
  let authSize = 0;
  let earliest = Infinity;
  let latest = 0;
  const src = new Set<string>();
  const dst = new Set<string>();
  const samples: SpeedSample[] = [];
  for (const l of lines) {
    volume += l.SizeBytes || 0;
    authSize = Math.max(authSize, l.RlsSizeBytes || 0);
    const t = l.TsUnix || 0;
    if (t) { earliest = Math.min(earliest, t); latest = Math.max(latest, t); }
    if (trim(l.SrcSite)) src.add(trim(l.SrcSite));
    if (trim(l.DstSite)) dst.add(trim(l.DstSite));
    const s = speedSample(l.SpeedKBs, l.SizeBytes);
    if (s) samples.push(s);
  }
  return {
    count: lines.length,
    volume,
    authSize,
    earliest: Number.isFinite(earliest) ? earliest : 0,
    latest,
    srcCount: src.size,
    dstCount: dst.size,
    section: topBy(lines, (l) => trim(l.Section)).key,
    speed: aggSpeed(samples),
  };
}

export type RankingSide = 'dst' | 'src';
export type RankingRow = { site: string; files: number; bytes: number; speed: number; first: number; last: number };

// Per site of one release: files, volume, speed and when its first and last
// file arrived (receiving side) or left (sending side). Receivers are ordered
// by their last file, so the list reads like a finishing order; senders by
// volume, so the main source comes first.
export function siteRanking(lines: RaceLine[], side: RankingSide): RankingRow[] {
  const bySite = new Map<string, RankingRow & { samples: SpeedSample[] }>();
  for (const l of lines) {
    const site = trim(side === 'dst' ? l.DstSite : l.SrcSite);
    if (!site) continue;
    const t = l.TsUnix || 0;
    let row = bySite.get(site);
    if (!row) {
      row = { site, files: 0, bytes: 0, speed: 0, first: t, last: t, samples: [] };
      bySite.set(site, row);
    }
    row.files += 1;
    row.bytes += l.SizeBytes || 0;
    if (t) { row.first = row.first ? Math.min(row.first, t) : t; row.last = Math.max(row.last, t); }
    const s = speedSample(l.SpeedKBs, l.SizeBytes);
    if (s) row.samples.push(s);
  }
  const rows = Array.from(bySite.values()).map(({ samples, ...row }) => ({ ...row, speed: aggSpeed(samples).avg }));
  return rows.sort(side === 'dst'
    ? (a, b) => a.last - b.last || b.bytes - a.bytes
    : (a, b) => b.bytes - a.bytes);
}
