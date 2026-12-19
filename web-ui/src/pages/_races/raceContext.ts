import { createContext, useContext } from 'react';
import { hashSiteColor } from '../_shared/siteColors';

// Site colours of the current view, shared by every site chip and route
// without passing them through each row.
export type RaceSites = { colors: Map<string, string> };

export const RaceSitesContext = createContext<RaceSites | null>(null);

export function useSiteColor(name: string): string {
  return useContext(RaceSitesContext)?.colors.get(name) ?? hashSiteColor(name);
}
