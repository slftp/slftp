import { tint } from '../../components/palette';
import type { ComponentType } from 'react';
import { Group, Paper, Text, UnstyledButton } from '@mantine/core';
import { IconArrowNarrowRight, IconChevronDown, IconChevronUp, IconSelector } from '@tabler/icons-react';
import { formatBytes, formatSpeed } from '../_shared/format';
import { getSortButtonLabel } from '../_shared/sortA11y';
import { SiteChip } from './SiteChip';
import { median, sortEntries, speedColor } from './statsTypes';
import type { RaceDirEntry, SortDir, SortState } from './statsTypes';

// One directional flow row: route (left → right), magnitude bar, share, bytes,
// speed, files. `reversed` puts the peer on the left (incoming: peer → self).
function FlowRow({ self, peer, bytes, files, speedKBs, speedMedian, max, total, color, colorOf, reversed }: {
  self: string;
  peer: string;
  bytes: number;
  files: number;
  speedKBs?: number;
  speedMedian: number;
  max: number;
  total: number;
  color: string;
  colorOf: (name: string) => string;
  reversed: boolean;
}) {
  const left = reversed ? peer : self;
  const right = reversed ? self : peer;
  const spd = speedKBs || 0;
  const barPct = max > 0 ? Math.max(2, Math.min(100, (bytes / max) * 100)) : 0; // vs largest route
  const sharePct = total > 0 ? (bytes / total) * 100 : 0; // share of the direction total
  return (
    <div className="sd-flow-row">
      <div className="sd-route">
        <SiteChip name={left} color={colorOf(left)} />
        <IconArrowNarrowRight size={16} style={{ color: 'var(--primary-light)', flexShrink: 0 }} aria-label="to" />
        <SiteChip name={right} color={colorOf(right)} />
      </div>
      <div className="sd-flow-bar" aria-hidden="true"><i style={{ width: `${barPct}%`, background: color }} /></div>
      <span className="sd-num sd-dim sd-share" style={{ fontWeight: 600, fontSize: '0.75rem' }}>{sharePct >= 0.1 ? `${sharePct.toFixed(0)}%` : ''}</span>
      <span className="sd-num sd-bytes" style={{ color }}>{formatBytes(bytes)}</span>
      <span className="sd-num sd-speed" style={{ color: spd > 0 ? speedColor(spd, speedMedian) : 'var(--mantine-color-dimmed)' }} title={spd > 0 ? 'Average speed' : 'No speed data'}>{spd > 0 ? formatSpeed(spd) : '—'}</span>
      {/* The column head says "Files"; the bare number fits the 76 px column
          up to six digits, "12,345 files" spilled past it. */}
      <span className="sd-num sd-dim sd-files" style={{ fontWeight: 500 }}>{files.toLocaleString()}</span>
    </div>
  );
}

// Sortable column caption (module scope so React keeps one component type).
function SortLabel({ k, children, firstDir = 'desc' as SortDir, sort, onSort }: { k: string; children: string; firstDir?: SortDir; sort: SortState; onSort: (key: string, firstDir?: SortDir) => void }) {
  const active = sort.key === k;
  return (
    <UnstyledButton
      type="button"
      onClick={() => onSort(k, firstDir)}
      aria-label={getSortButtonLabel(children, active, sort.dir)}
      style={{ display: 'inline-flex', color: 'inherit', cursor: 'pointer', userSelect: 'none' }}
    >
      <Group gap={3} wrap="nowrap">
        <Text component="span" size="0.625rem" fw="var(--fw-bold)" tt="uppercase" c={active ? 'var(--primary-light)' : 'dimmed'} style={{ letterSpacing: '0.05em' }}>{children}</Text>
        {active ? (sort.dir === 'asc' ? <IconChevronUp size={12} /> : <IconChevronDown size={12} />) : <IconSelector size={12} style={{ opacity: 0.35 }} />}
      </Group>
    </UnstyledButton>
  );
}

// A directional detail panel (Incoming or Outgoing): a sortable list of
// per-partner flow rows.
export function FlowPanel({ title, hint, icon: Icon, color, self, entries, totalBytes, reversed, colorOf, sort, onSort }: {
  title: string;
  hint: string;
  icon: ComponentType<{ size?: number; color?: string }>;
  color: string;
  self: string;
  entries: RaceDirEntry[];
  totalBytes: number;
  reversed: boolean;
  colorOf: (name: string) => string;
  sort: SortState;
  onSort: (key: string, firstDir?: SortDir) => void;
}) {
  const sorted = sortEntries(entries, sort);
  const max = entries.reduce((m, e) => Math.max(m, e.bytes), 0);
  // Median of the per-route speeds — reference for the relative row colouring.
  const speedMedian = median(entries.map((e) => e.avgSpeedKBs || 0));
  return (
    <Paper className="vision-card" p="md" radius="md">
      <Group gap={8} align="center" wrap="nowrap" mb={4}>
        <div style={{ display: 'flex', alignItems: 'center', justifyContent: 'center', width: 26, height: 26, borderRadius: 8, background: tint(color, 13), border: `1px solid ${tint(color, 33)}` }}>
          <Icon size={15} color={color} />
        </div>
        <Text fw="var(--fw-heavy)" tt="uppercase" size="sm" style={{ letterSpacing: '0.04em' }}>{title}</Text>
      </Group>
      <Text size="0.625rem" c="dimmed" mb={8}>{hint}</Text>

      {sorted.length === 0 ? (
        <Text size="sm" c="dimmed" ta="center" py="lg">No transfers in this direction.</Text>
      ) : (
        <div>
          <div className="sd-head sd-head-flow">
            <div><SortLabel k="site" firstDir="asc" sort={sort} onSort={onSort}>Route</SortLabel></div>
            <div className="sd-h-skip" />
            <div className="sd-hr sd-h-skip sd-share"><Text component="span" size="0.625rem" fw="var(--fw-bold)" tt="uppercase" c="dimmed" style={{ letterSpacing: '0.05em' }}>Share</Text></div>
            <div className="sd-hr"><SortLabel k="bytes" sort={sort} onSort={onSort}>Traffic</SortLabel></div>
            <div className="sd-hr"><SortLabel k="speed" sort={sort} onSort={onSort}>Speed</SortLabel></div>
            <div className="sd-hr"><SortLabel k="files" sort={sort} onSort={onSort}>Files</SortLabel></div>
          </div>
          {sorted.map((e) => (
            <FlowRow key={e.site} self={self} peer={e.site} bytes={e.bytes} files={e.files} speedKBs={e.avgSpeedKBs} speedMedian={speedMedian} max={max} total={totalBytes} color={color} colorOf={colorOf} reversed={reversed} />
          ))}
        </div>
      )}
    </Paper>
  );
}
