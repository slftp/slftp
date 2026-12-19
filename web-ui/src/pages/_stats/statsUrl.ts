import type { Period } from './statsTypes';

// Stats DB keeps the open site and the period in the URL, so browser Back
// leaves a site for the overview, a reload keeps the view and a link opens it
// directly. The names are namespaced: the tab bar keeps unknown parameters
// when switching tabs, and ?site= opens the Sites dialog on the Sites tab.
export const STATS_SITE_PARAM = 'statsSite';
export const STATS_PERIOD_PARAM = 'statsPeriod';
// A one-shot link from another tab (older links used it).
const LINK_SITE_PARAM = 'site';

const PERIODS: readonly Period[] = ['DAY', 'MONTH', 'YEAR'];

/** The open site ('*' = all sites). A ?site= link wins, it is the newest intent. */
export function statsSiteOf(params: URLSearchParams): string {
  const linked = params.get(LINK_SITE_PARAM)?.trim();
  if (linked) return linked.toUpperCase();
  return params.get(STATS_SITE_PARAM)?.trim() || '*';
}

/** The period; anything unknown falls back to the default DAY. */
export function statsPeriodOf(params: URLSearchParams): Period {
  const value = params.get(STATS_PERIOD_PARAM)?.toUpperCase();
  return PERIODS.find((period) => period === value) ?? 'DAY';
}

/**
 * The parameters with a new site and/or period. The defaults (all sites, DAY)
 * stay out of the URL, and a one-shot ?site= link is always used up.
 */
export function withStatsState(prev: URLSearchParams, change: { site?: string; period?: Period }): URLSearchParams {
  const next = new URLSearchParams(prev);
  next.delete(LINK_SITE_PARAM);
  if (change.site !== undefined) {
    if (change.site === '*') next.delete(STATS_SITE_PARAM);
    else next.set(STATS_SITE_PARAM, change.site);
  }
  if (change.period !== undefined) {
    if (change.period === 'DAY') next.delete(STATS_PERIOD_PARAM);
    else next.set(STATS_PERIOD_PARAM, change.period);
  }
  return next;
}

export const hasLinkSite = (params: URLSearchParams) => params.has(LINK_SITE_PARAM);
