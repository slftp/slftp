import { useMemo } from 'react';
import { useQuery } from '@tanstack/react-query';
import { apiClient } from '../../api/client';
import { SITE_PALETTE } from '../_shared/siteColors';
import { SLFTP_SITE_NAMES_QUERY, useSiteColorMap } from '../_shared/useSiteColors';
import { median } from './statsTypes';
import type { Period, RaceStatsResponse, SlowKickStatsResponse } from './statsTypes';

async function fetchStats<T>(method: string, body: Record<string, string | boolean>): Promise<T> {
  const { data } = await apiClient.post(`/ApiStatsService/${method}`, body);
  const payload = Array.isArray(data?.result) ? data.result[0] : data;
  return (typeof payload === 'string' ? JSON.parse(payload) : payload) as T;
}

export function useSlowKickStats(site: string, period: Period, enabled: boolean) {
  return useQuery({
    queryKey: ['slow-kick-stats', site, period],
    queryFn: () => fetchStats<SlowKickStatsResponse>('GetSlowKickStats', { TargetSite: site, Period: period }),
    enabled,
    staleTime: 30000,
    refetchInterval: enabled ? 30000 : false,
    refetchOnWindowFocus: false,
    retry: 1,
    // As for the race statistics below: only a period change keeps the old figures.
    placeholderData: (previous, previousQuery) => (previousQuery?.queryKey[1] === site ? previous : undefined),
  });
}

// The two queries behind the page (known site names, race statistics) and the
// values derived from them.
export function useStatsData(site: string, period: Period) {
  // Per-partner breakdown (inBySite/outBySite) is only shown — and only useful —
  // for a single selected site, so request it exactly then. The all-sites
  // overview never renders it, so fetching it there would just be wasted load.
  const detailed = site !== '*';

  const { data: sitesList } = useQuery(SLFTP_SITE_NAMES_QUERY);

  const siteOptions = useMemo(() => {
    const names = Array.from(new Set(sitesList ?? [])).sort((a, b) => a.localeCompare(b));
    return [
      { value: '*', label: 'All sites (*)' },
      ...names.map((name) => ({ value: name, label: name })),
    ];
  }, [sitesList]);

  const query = useQuery({
    queryKey: ['race-stats', site, period, detailed],
    queryFn: () => fetchStats<RaceStatsResponse>('GetRaceStats', { SiteName: site, Period: period, Detailed: detailed }),
    staleTime: 30000,
    refetchInterval: 30000,
    refetchOnWindowFocus: false,
    retry: 1,
    // A new period of the same site keeps the old figures on screen (dimmed)
    // until the new ones arrive; a different site starts empty so it can never
    // show another site's numbers.
    placeholderData: (previous, previousQuery) => (previousQuery?.queryKey[1] === site ? previous : undefined),
  });
  const data = query.data;

  const statsSites = useMemo(() => data?.sites ?? [], [data]);
  const totals = useMemo(() => {
    const totalInBytes = statsSites.reduce((acc, s) => acc + (s.inBytes ?? 0), 0);
    const totalOutBytes = statsSites.reduce((acc, s) => acc + (s.outBytes ?? 0), 0);
    const totalInFiles = statsSites.reduce((acc, s) => acc + (s.inFiles ?? 0), 0);
    const totalOutFiles = statsSites.reduce((acc, s) => acc + (s.outFiles ?? 0), 0);
    return {
      totalInBytes, totalOutBytes, totalInFiles, totalOutFiles,
      totalBytes: totalInBytes + totalOutBytes,
      totalFiles: totalInFiles + totalOutFiles,
      // Sites no longer configured are not listed, so in and out can differ slightly.
      transferredBytes: Math.max(totalInBytes, totalOutBytes),
      transferredFiles: Math.max(totalInFiles, totalOutFiles),
    };
  }, [statsSites]);

  const selectedSite = site === '*' ? null : statsSites[0] ?? null;

  // One colour per site on every view and in Races (useSiteColorMap); names in
  // view that slftp no longer has follow the configured sites.
  const namesInView = useMemo(() => {
    const names = statsSites.map((s) => s.name);
    if (selectedSite) {
      names.push(selectedSite.name);
      (selectedSite.inBySite ?? []).forEach((e) => names.push(e.site));
      (selectedSite.outBySite ?? []).forEach((e) => names.push(e.site));
    }
    return names;
  }, [statsSites, selectedSite]);
  const colorMap = useSiteColorMap(namesInView);
  const colorOf = (name: string) => colorMap.get(name.trim()) ?? SITE_PALETTE[0];

  // Medians for the green/amber/red colouring of the avg-speed columns.
  const inSpeedMedian = useMemo(() => median(statsSites.map((s) => s.inAvgSpeedKBs || 0)), [statsSites]);
  const outSpeedMedian = useMemo(() => median(statsSites.map((s) => s.outAvgSpeedKBs || 0)), [statsSites]);

  return {
    query, data, siteOptions, statsSites, totals, selectedSite, colorOf, inSpeedMedian, outSpeedMedian,
  };
}
