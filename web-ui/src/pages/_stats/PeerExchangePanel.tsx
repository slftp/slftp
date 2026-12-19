import { useState } from 'react';
import { Group, Paper, Text, UnstyledButton } from '@mantine/core';
import { IconArrowLeft, IconArrowRight, IconArrowsLeftRight, IconChevronDown, IconChevronUp, IconSelector } from '@tabler/icons-react';
import { formatBytes } from '../_shared/format';
import { getSortButtonLabel } from '../_shared/sortA11y';
import { SiteChip } from './SiteChip';
import { IN_COLOR, OUT_COLOR } from './statsTypes';
import type { RaceDirEntry, SortDir } from './statsTypes';

// Head-to-head peer comparison for the selected site: merges the incoming and
// outgoing per-partner figures into one row per peer, drawn as a diverging bar
// (left = peer → self, right = self → peer) so the balance of each exchange is
// obvious at a glance. `self` is the selected site.
type PeerSortKey = 'peer' | 'in' | 'out' | 'net' | 'total';

// Sortable column caption for PeerExchangePanel — module scope (see SortLabel).
function SortCap({ k, children, align = 'left', color, sort, onSort }: { k: PeerSortKey; children: string; align?: 'left' | 'right'; color?: string; sort: { key: PeerSortKey; dir: SortDir }; onSort: (key: PeerSortKey) => void }) {
  const active = sort.key === k;
  return (
    <UnstyledButton
      type="button"
      onClick={() => onSort(k)}
      aria-label={getSortButtonLabel(children, active, sort.dir)}
      style={{ display: 'inline-flex', color: 'inherit', cursor: 'pointer', userSelect: 'none' }}
    >
      <Group gap={3} wrap="nowrap" justify={align === 'right' ? 'flex-end' : 'flex-start'}>
        <Text component="span" size="0.625rem" fw="var(--fw-bold)" tt="uppercase" style={{ letterSpacing: '0.05em', color: color ?? (active ? 'var(--primary-light)' : 'var(--mantine-color-dimmed)') }}>{children}</Text>
        {active ? (sort.dir === 'asc' ? <IconChevronUp size={12} /> : <IconChevronDown size={12} />) : <IconSelector size={12} style={{ opacity: 0.35 }} />}
      </Group>
    </UnstyledButton>
  );
}

export function PeerExchangePanel({ self, inEntries, outEntries, colorOf }: {
  self: string;
  inEntries: RaceDirEntry[];
  outEntries: RaceDirEntry[];
  colorOf: (name: string) => string;
}) {
  const [sort, setSort] = useState<{ key: PeerSortKey; dir: SortDir }>({ key: 'total', dir: 'desc' });
  const onSort = (key: PeerSortKey) =>
    setSort((p) => (p.key === key ? { key, dir: p.dir === 'asc' ? 'desc' : 'asc' } : { key, dir: key === 'peer' ? 'asc' : 'desc' }));

  const map = new Map<string, { peer: string; inB: number; outB: number }>();
  const bump = (site: string, key: 'inB' | 'outB', bytes: number) => {
    const m = map.get(site) || { peer: site, inB: 0, outB: 0 };
    m[key] += bytes;
    map.set(site, m);
  };
  for (const e of inEntries) bump(e.site, 'inB', e.bytes);
  for (const e of outEntries) bump(e.site, 'outB', e.bytes);
  const maxHalf = Array.from(map.values()).reduce((m, r) => Math.max(m, r.inB, r.outB), 0);
  const val = (r: { peer: string; inB: number; outB: number }): string | number => {
    switch (sort.key) {
      case 'peer': return r.peer.toLowerCase();
      case 'in': return r.inB;
      case 'out': return r.outB;
      case 'net': return r.outB - r.inB;
      default: return r.inB + r.outB;
    }
  };
  const rows = Array.from(map.values()).sort((a, b) => {
    const av = val(a), bv = val(b);
    const c = typeof av === 'string' && typeof bv === 'string' ? av.localeCompare(bv) : (av as number) - (bv as number);
    return sort.dir === 'asc' ? c : -c;
  });
  if (!rows.length) return null;

  return (
    <Paper className="vision-card" p="md" radius="md">
      <Group gap={8} align="center" wrap="nowrap" mb={2}>
        <div style={{ display: 'flex', alignItems: 'center', justifyContent: 'center', width: 26, height: 26, borderRadius: 8, background: 'color-mix(in srgb, var(--primary-light) 18%, transparent)', border: '1px solid color-mix(in srgb, var(--primary-light) 40%, transparent)' }}>
          <IconArrowsLeftRight size={15} style={{ color: 'var(--primary-light)' }} />
        </div>
        <Text fw="var(--fw-heavy)" tt="uppercase" size="sm" style={{ letterSpacing: '0.04em' }}>Peer exchange</Text>
      </Group>
      <Text size="0.625rem" c="dimmed" mb={10}>{self} traffic per peer — left bar = in (from peer), right bar = out (to peer).</Text>

      <div className="sd-head sd-head-peer">
        <div><SortCap k="peer" sort={sort} onSort={onSort}>Peer</SortCap></div>
        <div className="sd-hr"><SortCap k="in" align="right" color={IN_COLOR} sort={sort} onSort={onSort}>In</SortCap></div>
        <div className="sd-h-skip" />
        <div><SortCap k="out" color={OUT_COLOR} sort={sort} onSort={onSort}>Out</SortCap></div>
        <div className="sd-hr"><SortCap k="net" align="right" sort={sort} onSort={onSort}>Net</SortCap></div>
      </div>
      {rows.map((r) => {
        const inPct = maxHalf > 0 ? Math.min(100, (r.inB / maxHalf) * 100) : 0;
        const outPct = maxHalf > 0 ? Math.min(100, (r.outB / maxHalf) * 100) : 0;
        const net = r.outB - r.inB;
        const netColor = net === 0 ? 'var(--mantine-color-dimmed)' : net > 0 ? OUT_COLOR : IN_COLOR;
        return (
          <div key={r.peer} className="sd-peer-row">
            <div className="sd-peer" style={{ overflow: 'hidden' }}><SiteChip name={r.peer} color={colorOf(r.peer)} /></div>
            <span className="sd-num sd-in" style={{ color: IN_COLOR }}>{formatBytes(r.inB, '—')}</span>
            {/* diverging bar: in grows leftward from the centre, out grows rightward */}
            <div className="sd-diverge" aria-hidden="true">
              <div><i style={{ width: `${inPct}%`, background: IN_COLOR }} /></div>
              <span />
              <div><i style={{ width: `${outPct}%`, background: OUT_COLOR }} /></div>
            </div>
            <span className="sd-num sd-out" style={{ color: OUT_COLOR, textAlign: 'left' }}>{formatBytes(r.outB, '—')}</span>
            <span className="sd-net" title={net === 0 ? 'Balanced' : net > 0 ? 'More went out than came in' : 'More came in than went out'}>
              {net !== 0 && (net > 0 ? <IconArrowRight size={13} style={{ color: netColor }} /> : <IconArrowLeft size={13} style={{ color: netColor }} />)}
              <Text size="xs" fw="var(--fw-bold)" ff="monospace" style={{ color: netColor }}>{net === 0 ? '—' : formatBytes(Math.abs(net))}</Text>
            </span>
          </div>
        );
      })}
    </Paper>
  );
}
