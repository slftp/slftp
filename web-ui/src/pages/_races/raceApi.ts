import { apiClient } from '../../api/client';

export type RaceTransfer = {
  Id: number;
  TsUnix: number;
  SrcSite: string;
  DstSite: string;
  Section: string;
  Release: string;
  FileName: string;
  SizeBytes: number;
};

export type RaceRelease = {
  Release: string;
  Section: string;
  EarliestTsUnix: number;
  LatestTsUnix: number;
  TransferCount: number;
  SumSizeBytes: number;
};

type RacePage<T> = {
  enabled: boolean;
  error: string;
  hasMore: boolean;
  items: T[];
};

type ReleasePage = RacePage<RaceRelease> & { sections: string[] };
type TransferPage = RacePage<RaceTransfer> & {
  sites: { Site: string; TransferCount: number; SumSizeBytes: number }[];
};

export const RACE_PAGE_SIZE = 100;

function unwrapRaceResponse(data: unknown): unknown {
  if (data && typeof data === 'object' && 'result' in data && Array.isArray(data.result)) {
    data = data.result[0];
  }
  return typeof data === 'string' ? JSON.parse(data) : data;
}

async function raceRequest<T>(
  method: string,
  params: Record<string, string | number>,
  signal: AbortSignal,
): Promise<T> {
  const { data } = await apiClient.post(`/ApiRacesService/${method}`, params, { signal });
  const result = unwrapRaceResponse(data);
  if (!result || typeof result !== 'object' || !('items' in result) || !Array.isArray(result.items)) {
    throw new Error('Invalid response from the race stats service.');
  }
  if ('error' in result && typeof result.error === 'string' && result.error) {
    throw new Error(result.error === 'stats disabled' ? 'The slFtp stats database is disabled.' : result.error);
  }
  return result as T;
}

export const fetchRaceReleases = (
  page: number, lookbackSeconds: number, search: string, sections: string, signal: AbortSignal,
) => raceRequest<ReleasePage>('GetRaceReleases', {
  Page: page,
  PageSize: RACE_PAGE_SIZE,
  SinceUnix: lookbackSeconds ? Math.floor(Date.now() / 1000) - lookbackSeconds : 0,
  Search: search,
  Sections: sections,
}, signal);

export const fetchRaceTransfers = (
  release: string, page: number, sections: string, search: string, destination: string, signal: AbortSignal,
) => raceRequest<TransferPage>('GetRaceReleaseDetails', {
  Release: release, Page: page, PageSize: RACE_PAGE_SIZE, Sections: sections, Search: search, Destination: destination,
}, signal);

export const fetchRecentTransfers = (signal: AbortSignal) =>
  raceRequest<RacePage<RaceTransfer>>('GetRaces', { Page: 1, PageSize: 10, SinceUnix: 0 }, signal);

export async function fetchRaceSections(signal: AbortSignal): Promise<string[]> {
  const { data } = await apiClient.post('/ApiSitesService/GetAvailableSections', {}, { signal });
  const result = unwrapRaceResponse(data);
  return Array.isArray(result) ? result.filter((item): item is string => typeof item === 'string' && !!item.trim()) : [];
}
