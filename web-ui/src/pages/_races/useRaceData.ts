import { useMemo } from 'react';
import { keepPreviousData, useInfiniteQuery, useQuery, useQueryClient } from '@tanstack/react-query';
import type { RaceLine } from '../_shared/raceLines';
import { fetchKnownSections, fetchRecentLines, fetchReleasesPage, fetchReleaseTransfers, TRANSFERS_PAGE_SIZE } from './raceApi';
import { PERIODS, type RacePeriod, type ReleaseSummary } from './raceTypes';

const REFRESH_MS = 30000;

// Releases of the period, newest first, one server page (100) at a time.
// Search and sections filter on the server, so they reach the whole database.
export function useReleaseList({ period, search, sections, enabled, autoRefresh }: {
  period: RacePeriod; search: string; sections: string[]; enabled: boolean; autoRefresh: boolean;
}) {
  const secs = PERIODS.find((p) => p.value === period)?.secs ?? 0;
  const query = useInfiniteQuery({
    queryKey: ['race-releases', period, search, sections],
    queryFn: ({ pageParam }) => fetchReleasesPage({
      page: pageParam,
      sinceUnix: secs ? Math.floor(Date.now() / 1000) - secs : 0,
      search,
      sections,
    }),
    initialPageParam: 1,
    getNextPageParam: (last, all) => (last.hasMore ? all.length + 1 : undefined),
    enabled,
    // Keep the current list on screen while another period or search loads.
    placeholderData: keepPreviousData,
    staleTime: REFRESH_MS,
    refetchInterval: autoRefresh && enabled ? REFRESH_MS : false,
    refetchOnWindowFocus: false,
  });
  // New races between page loads shift the pages; drop a release seen twice.
  const releases = useMemo(() => {
    const seen = new Set<string>();
    const out: ReleaseSummary[] = [];
    for (const page of query.data?.pages ?? []) {
      for (const r of page.items) if (!seen.has(r.Release)) { seen.add(r.Release); out.push(r); }
    }
    return out;
  }, [query.data]);
  return { ...query, releases };
}

/** Newest transfers for the recent-activity panel, independent of the period. */
export function useRecentLines({ enabled, autoRefresh }: { enabled: boolean; autoRefresh: boolean }) {
  return useQuery({
    queryKey: ['race-recent-lines'],
    queryFn: fetchRecentLines,
    enabled,
    placeholderData: keepPreviousData,
    staleTime: REFRESH_MS,
    refetchInterval: autoRefresh && enabled ? REFRESH_MS : false,
    refetchOnWindowFocus: false,
  });
}

const transfersQuery = (release: string) => ({
  queryKey: ['race-transfers', release],
  queryFn: ({ pageParam }: { pageParam: number }) => fetchReleaseTransfers(release, pageParam),
  initialPageParam: 1,
  getNextPageParam: (last: RaceLine[], all: RaceLine[][]) => (last.length === TRANSFERS_PAGE_SIZE ? all.length + 1 : undefined),
});

/**
 * Reads the first page of a release's transfers before the view opens, so it
 * opens complete (and, in Vision, animates into the finished view) instead of
 * showing a skeleton first. Gives up waiting after `maxWaitMs`.
 */
export function usePrefetchRelease() {
  const qc = useQueryClient();
  return (release: string, maxWaitMs = 450) => Promise.race([
    qc.prefetchInfiniteQuery({ ...transfersQuery(release), staleTime: REFRESH_MS }).catch(() => undefined),
    new Promise((resolve) => { window.setTimeout(resolve, maxWaitMs); }),
  ]);
}

/** All logged transfers of one release, 500 per server page. */
export function useReleaseTransfers({ release, autoRefresh }: { release: string; autoRefresh: boolean }) {
  const query = useInfiniteQuery({
    ...transfersQuery(release),
    enabled: release !== '',
    staleTime: REFRESH_MS,
    refetchInterval: autoRefresh && release !== '' ? REFRESH_MS : false,
    refetchOnWindowFocus: false,
  });
  const lines = useMemo(() => {
    const seen = new Set<number>();
    const out: RaceLine[] = [];
    for (const page of query.data?.pages ?? []) {
      for (const l of page) if (!seen.has(l.Id)) { seen.add(l.Id); out.push(l); }
    }
    return out;
  }, [query.data]);
  return { ...query, lines };
}

/** slftp's defined sections (same cache as the Rules page); they change rarely. */
export function useKnownSections() {
  return useQuery({ queryKey: ['available-sections'], queryFn: fetchKnownSections, staleTime: 300000, refetchOnWindowFocus: false });
}
