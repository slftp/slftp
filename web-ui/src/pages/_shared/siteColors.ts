// Shared per-site colour coding for the statistics pages (Races, Stats DB, …).
//
import { SITE_PALETTE } from '../../components/palette';

// Curated palette (palette.css) so the same site maps to the same colour everywhere.
// Ordered for MAXIMUM perceptual separation in the early slots: the first ~8
// entries are spread right around the colour wheel so a handful of sites never
// land on look-alike hues. Near-neighbours (sky≈blue, lime≈emerald, yellow≈
// amber) are pushed to the tail, only reached once many sites are in view.
export { SITE_PALETTE };

/**
 * Sequential colour assignment over the sites actually in view: trimmed,
 * deduped and sorted, then handed palette entries in order — so distinct sites
 * always get distinct colours (no hash collisions) until the palette is
 * exhausted, at which point it cycles.
 */
export function buildSiteColorMap(names: (string | undefined)[]): Map<string, string> {
  const uniq = Array.from(new Set(names.map((n) => (n || '').trim()).filter(Boolean))).sort((a, b) => a.localeCompare(b));
  const m = new Map<string, string>();
  uniq.forEach((n, i) => m.set(n, SITE_PALETTE[i % SITE_PALETTE.length]));
  return m;
}

/**
 * Like buildSiteColorMap, but the base names (all configured sites) get their
 * colours first and keep them; extra names (only in the history) follow. A
 * site's colour then does not depend on which other sites a view shows.
 * Beyond the palette's 14 entries colours repeat.
 */
export function buildStableSiteColorMap(base: (string | undefined)[], extra: (string | undefined)[] = []): Map<string, string> {
  const clean = (names: (string | undefined)[]) => Array.from(new Set(names.map((n) => (n || '').trim()).filter(Boolean))).sort((a, b) => a.localeCompare(b));
  const first = clean(base);
  const known = new Set(first);
  const ordered = [...first, ...clean(extra).filter((n) => !known.has(n))];
  const m = new Map<string, string>();
  ordered.forEach((n, i) => m.set(n, SITE_PALETTE[i % SITE_PALETTE.length]));
  return m;
}

/**
 * Fallback hash (used when a site isn't in the active assignment map, e.g. a
 * chip rendered outside the provider). A direct name→index hash can collide,
 * so the primary path is the sequential map above.
 */
export function hashSiteColor(name: string): string {
  let h = 0;
  for (let i = 0; i < name.length; i++) h = (h * 31 + name.charCodeAt(i)) >>> 0;
  return SITE_PALETTE[h % SITE_PALETTE.length];
}
