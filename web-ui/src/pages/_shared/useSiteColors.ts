import { useMemo } from 'react';
import { useQuery } from '@tanstack/react-query';
import { apiClient } from '../../api/client';
import { buildStableSiteColorMap } from './siteColors';

// slftp's configured site names. Shared by Stats DB (site picker) and the site
// colours of Stats DB and Races, so both read one cached list.
export const SLFTP_SITE_NAMES_QUERY = {
  queryKey: ['sites-for-stats'],
  queryFn: async (): Promise<string[]> => {
    const res = await apiClient.post('/ApiSitesService/GetSites', { Filter: '' });
    let responseData = res.data;
    if (res.data.result && Array.isArray(res.data.result)) {
      responseData = res.data.result[0];
    }
    const rawSites = responseData?.Sites;
    if (!rawSites) return [];
    try {
      const parsed = typeof rawSites === 'string' ? JSON.parse(rawSites) : rawSites;
      if (!Array.isArray(parsed)) return [];
      return parsed.map((s: { name?: unknown }) => s?.name).filter((n): n is string => typeof n === 'string' && n.length > 0);
    } catch {
      return [];
    }
  },
  staleTime: 30000,
  refetchInterval: 30000,
  refetchOnWindowFocus: false,
};

/**
 * One colour per site that stays the same on every page and view: assigned
 * over all configured sites first, so a site keeps its colour whichever sites
 * a view shows. Names only in the history (removed sites) come after them.
 */
export function useSiteColorMap(inView: (string | undefined)[]): Map<string, string> {
  const { data: configured } = useQuery(SLFTP_SITE_NAMES_QUERY);
  const key = inView.join('\n');
  // eslint-disable-next-line react-hooks/exhaustive-deps -- key stands for inView
  return useMemo(() => buildStableSiteColorMap(configured ?? [], inView), [configured, key]);
}
