import { apiClient } from '../../api/client';
import { extractRaceLines, type RaceLine } from '../_shared/raceLines';
import type { ReleasesPage } from './raceTypes';

export const RELEASES_PAGE_SIZE = 100;
export const TRANSFERS_PAGE_SIZE = 500;
/** Newest transfers behind the "Recent activity" panel. */
export const RECENT_LINES = 500;

// Unwrap the slftp envelope ({ result: [payload] }, payload possibly a JSON string).
function unwrap(resData: unknown): unknown {
  let result: unknown = resData;
  const env = resData as { result?: unknown };
  if (env?.result && Array.isArray(env.result)) result = env.result[0];
  if (typeof result === 'string') {
    try { return JSON.parse(result); } catch { return {}; }
  }
  return result;
}

const errorText = (error: string) => (error === 'stats disabled' ? 'The slftp stats database is disabled.' : error);

// The server reports its errors inside a normal response; without this check they look like "no transfers".
function linesOrThrow(resData: unknown): RaceLine[] {
  const error = (unwrap(resData) as { error?: unknown } | undefined)?.error;
  if (typeof error === 'string' && error) throw new Error(errorText(error));
  return extractRaceLines(resData);
}

export function extractRaceReleases(resData: unknown): ReleasesPage {
  const obj = unwrap(resData) as { items?: unknown; hasMore?: unknown; error?: unknown };
  const rawItems = (Array.isArray(obj?.items) ? obj.items : []) as Array<{
    Release?: string; Section?: string; EarliestTsUnix?: number; LatestTsUnix?: number;
    TransferCount?: number; SumSizeBytes?: number; AuthSizeBytes?: number; AvgSpeedKBs?: number;
  }>;
  return {
    items: rawItems.filter((i) => (i.Release || '').trim()).map((i) => ({
      Release: (i.Release || '').trim(),
      Section: i.Section || '',
      EarliestTsUnix: i.EarliestTsUnix || 0,
      LatestTsUnix: i.LatestTsUnix || 0,
      TransferCount: i.TransferCount || 0,
      TotalSizeBytes: (i.AuthSizeBytes || 0) > 0 ? (i.AuthSizeBytes as number) : (i.SumSizeBytes || 0),
      AvgSpeedKBs: i.AvgSpeedKBs || 0,
    })),
    hasMore: Boolean(obj?.hasMore),
    error: typeof obj?.error === 'string' ? obj.error : '',
  };
}

// One page of releases, newest first. Search and sections are only sent when
// set, so the plain list also works against a backend without these filters.
export async function fetchReleasesPage({ page, sinceUnix, search, sections }: {
  page: number; sinceUnix: number; search: string; sections: string[];
}): Promise<ReleasesPage> {
  const body: Record<string, unknown> = { Page: page, PageSize: RELEASES_PAGE_SIZE, SinceUnix: sinceUnix };
  if (search) body.Search = search;
  if (sections.length) body.Sections = sections.join(',');
  const res = await apiClient.post('/ApiRacesService/GetRaceReleases', body);
  const parsed = extractRaceReleases(res.data);
  if (parsed.error) throw new Error(errorText(parsed.error));
  return parsed;
}

export async function fetchRecentLines(): Promise<RaceLine[]> {
  const res = await apiClient.post('/ApiRacesService/GetRaces', { Page: 1, PageSize: RECENT_LINES, SinceUnix: 0 });
  return linesOrThrow(res.data);
}

export async function fetchReleaseTransfers(release: string, page: number): Promise<RaceLine[]> {
  const res = await apiClient.post('/ApiRacesService/GetReleaseTransfers', {
    Release: release, Page: page, PageSize: TRANSFERS_PAGE_SIZE, SinceUnix: 0,
  });
  return linesOrThrow(res.data);
}

/** Every section defined in slftp, so the section filter also offers sections without recent races. */
export async function fetchKnownSections(): Promise<string[]> {
  const res = await apiClient.post('/ApiSitesService/GetAvailableSections', {});
  const raw = unwrap(res.data);
  return Array.isArray(raw) ? raw.filter((s): s is string => typeof s === 'string') : [];
}
