import { useMemo, useState } from 'react';
import { Group, Paper, ScrollArea, SegmentedControl, Table, Text, Tooltip } from '@mantine/core';
import type { RaceLine } from '../_shared/raceLines';
import { SpeedInfo } from '../_shared/SpeedInfo';
import { GLASS_TOOLTIP_STYLES } from '../../components/tooltip';
import { siteRanking, type RankingSide } from './raceAggregate';
import { formatFull, formatOffset, formatSpan } from './raceFormat';
import { SiteChip, SizeCell, SpeedCell } from './RaceCells';
import { median } from './raceSpeed';
import './Races.css';

const HINT = {
  dst: 'Receiving sites in the order their last file arrived, counted from the first transfer of the race. Click a site to show only its transfers.',
  src: 'Sending sites by volume. Click a site to show only its transfers.',
};

// Per-site view of one release: who received (or sent) how much, how fast and
// when, so a slow or late site stands out at once.
export function SiteRanking({ lines, raceStart, onPick, picked }: {
  lines: RaceLine[];
  raceStart: number;
  onPick: (side: RankingSide, site: string) => void;
  picked: { dst: string[]; src: string[] };
}) {
  const [side, setSide] = useState<RankingSide>('dst');
  const rows = useMemo(() => siteRanking(lines, side), [lines, side]);
  const maxBytes = Math.max(0, ...rows.map((r) => r.bytes));
  const reference = median(rows.map((r) => r.speed));
  if (!rows.length) return null;

  return (
    <Paper className="vision-card" p="md" radius="md">
      <Group justify="space-between" align="center" gap="sm" mb="sm">
        <Group gap={6} wrap="nowrap">
          <Text size="xs" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>
            {side === 'dst' ? 'Finishing order' : 'Sources'}
          </Text>
          <Text size="xs" c="dimmed">· {rows.length} {rows.length === 1 ? 'site' : 'sites'}</Text>
        </Group>
        <SegmentedControl size="xs" value={side} onChange={(v) => setSide(v === 'src' ? 'src' : 'dst')} data={[{ label: 'Received', value: 'dst' }, { label: 'Sent', value: 'src' }]} />
      </Group>
      <Text size="xs" c="dimmed" mb="xs">{HINT[side]}</Text>
      <ScrollArea type="auto">
        <Table className="ra-table ra-ranking" verticalSpacing={6} horizontalSpacing="sm" highlightOnHover>
          <Table.Thead>
            <Table.Tr>
              <Table.Th scope="col" ta="right" className="ra-hide-sm">#</Table.Th>
              <Table.Th scope="col">Site</Table.Th>
              <Table.Th scope="col" ta="right" className="ra-hide-sm">Files</Table.Th>
              <Table.Th scope="col">Volume</Table.Th>
              <Table.Th scope="col"><Group gap={4} wrap="nowrap">Avg speed <SpeedInfo /></Group></Table.Th>
              <Table.Th scope="col" className="ra-hide-sm">{side === 'dst' ? 'First → last file' : 'First → last sent'}</Table.Th>
              <Table.Th scope="col" ta="right" className="ra-hide-sm">Took</Table.Th>
            </Table.Tr>
          </Table.Thead>
          <Table.Tbody>
            {rows.map((r, i) => {
              const active = picked[side].includes(r.site);
              return (
                <Table.Tr key={r.site} data-active={active || undefined} className="ra-rank-row">
                  <Table.Td ta="right" className="ra-hide-sm"><span className="ra-num ra-dim">{i + 1}</span></Table.Td>
                  <Table.Td>
                    <button
                      type="button" className="ra-pick" onClick={() => onPick(side, r.site)}
                      aria-pressed={active}
                      aria-label={`${active ? 'Stop filtering by' : 'Show only transfers of'} ${r.site}`}
                    >
                      <SiteChip name={r.site} />
                    </button>
                  </Table.Td>
                  <Table.Td ta="right" className="ra-hide-sm"><span className="ra-num">{r.files.toLocaleString()}</span></Table.Td>
                  <Table.Td><SizeCell bytes={r.bytes} max={maxBytes} /></Table.Td>
                  <Table.Td><SpeedCell kbs={r.speed} reference={reference} /></Table.Td>
                  <Table.Td className="ra-hide-sm">
                    <Tooltip label={`${formatFull(r.first)} → ${formatFull(r.last)}`} withArrow styles={GLASS_TOOLTIP_STYLES}>
                      <span className="ra-num ra-dim">{formatOffset(r.first - raceStart)} → {formatOffset(r.last - raceStart)}</span>
                    </Tooltip>
                  </Table.Td>
                  <Table.Td ta="right" className="ra-hide-sm"><span className="ra-num">{formatSpan(r.last - r.first)}</span></Table.Td>
                </Table.Tr>
              );
            })}
          </Table.Tbody>
        </Table>
      </ScrollArea>
    </Paper>
  );
}
