import { apiClient } from '../../api/client';
import type { Site } from '../../api/client';

export async function fetchSites(): Promise<Site[]> {
  const res = await apiClient.post('/ApiSitesService/GetSites', { Filter: '' });
  const data = Array.isArray(res.data?.result) ? res.data.result[0] : res.data;
  const sites: unknown = typeof data.Sites === 'string' ? JSON.parse(data.Sites) : data.Sites;
  if (!Array.isArray(sites)) throw new Error('Invalid sites response');
  return sites as Site[];
}
