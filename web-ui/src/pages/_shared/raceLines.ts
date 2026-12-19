// Pure race-line helpers shared between the Races page and the dashboard.
// Kept out of Races.tsx so a component file only exports components (react-refresh
// fast-refresh requirement) — Dashboard imports extractRaceLines/topGroups here.

export type RaceLine = {
  Id: number;
  TsUnix: number;
  SrcSite: string;
  DstSite: string;
  Section: string;
  Release: string;
  FileName: string;
  SizeBytes: number;
  RlsSizeBytes?: number; // authoritative full release size (0/undefined = not recorded → fall back to summed per-file size)
  SpeedKBs?: number; // transfer speed KB/s (0/undefined = unknown, e.g. legacy rows)
};

export type Group2 = { name: string; count: number; volume: number };

function parseMaybeJsonArray(value: unknown): unknown[] {
  if (Array.isArray(value)) return value;
  if (typeof value === 'string') {
    try {
      const parsed = JSON.parse(value);
      return Array.isArray(parsed) ? parsed : [];
    } catch {
      return [];
    }
  }
  return [];
}

// Unwrap the slftp API envelope ({ result: [payload] }, payload maybe JSON string)
// and pull out the row array (either bare or under an `items` key).
export function extractRaceLines(resData: unknown): RaceLine[] {
  let result: unknown = resData;
  const env = resData as { result?: unknown };
  if (env?.result && Array.isArray(env.result)) result = env.result[0];

  let parsed: unknown = result;
  if (typeof result === 'string') {
    try { parsed = JSON.parse(result); } catch { parsed = {}; }
  }
  const obj = parsed as { items?: unknown };
  const items = obj?.items ? parseMaybeJsonArray(obj.items) : parseMaybeJsonArray(parsed);
  return items as RaceLine[];
}

// Aggregate race lines into the top groups by transfer count, either per section
// or per source → destination route. Independent of any time window (unlike a
// time histogram, which over a single loaded page is skewed), so it stays
// meaningful regardless of how much history is loaded.
export function topGroups(lines: RaceLine[], by: 'section' | 'route', limit: number): Group2[] {
  const m = new Map<string, Group2>();
  for (const r of lines) {
    let key = '';
    if (by === 'section') {
      key = (r.Section || '').trim();
    } else {
      const src = (r.SrcSite || '').trim();
      const dst = (r.DstSite || '').trim();
      if (src && dst) key = `${src} → ${dst}`;
    }
    if (!key) continue;
    const e = m.get(key) || { name: key, count: 0, volume: 0 };
    e.count += 1;
    e.volume += r.SizeBytes || 0;
    m.set(key, e);
  }
  return Array.from(m.values()).sort((a, b) => b.count - a.count).slice(0, limit);
}
