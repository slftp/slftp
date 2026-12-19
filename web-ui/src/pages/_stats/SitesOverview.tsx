import { PALETTE } from '../../components/palette';
import { useMemo } from 'react';
import { useMediaQuery } from '@mantine/hooks';
import { ActionIcon, Box, Card, Group, Select, Table, Text, Title, UnstyledButton } from '@mantine/core';
import { IconArrowNarrowRight, IconSortAscending, IconSortDescending } from '@tabler/icons-react';
import { RATIO_LEGEND, formatBytes, formatSpeed, getRatioMeta } from '../_shared/format';
import { SpeedInfo } from '../_shared/SpeedInfo';
import { useRowLight } from '../_shared/useRowLight';
import '../_shared/RowLight.css';
import '../_shared/statsShared.css';
import { Bar } from '../_shared/Bars';
import { SiteChip } from './SiteChip';
import { SiteCards } from './SiteCards';
import { SortableTh } from '../_shared/SortableTh';
import { IN_COLOR, OUT_COLOR, speedColor } from './statsTypes';
import type { RaceSiteStats, SortDir, SortState } from './statsTypes';
import type { StatsTotals } from './StatsKpis';
import '../_shared/stickyTable.css';

function siteSortValue(s: RaceSiteStats, key: string): string | number {
  switch (key) {
    case 'name': return s.name.toLowerCase();
    case 'ratio': return s.outBytes === 0 ? (s.inBytes > 0 ? Infinity : 0) : s.inBytes / s.outBytes;
    case 'in': return s.inBytes;
    case 'out': return s.outBytes;
    case 'inspeed': return s.inAvgSpeedKBs || 0;
    case 'outspeed': return s.outAvgSpeedKBs || 0;
    case 'files': return s.inFiles + s.outFiles;
    case 'total':
    default: return s.inBytes + s.outBytes;
  }
}

const SORT_OPTIONS: { value: string; label: string; firstDir: SortDir }[] = [
  { value: 'total', label: 'Total traffic', firstDir: 'desc' },
  { value: 'name', label: 'Name', firstDir: 'asc' },
  { value: 'ratio', label: 'Ratio', firstDir: 'asc' },
  { value: 'in', label: 'Incoming', firstDir: 'desc' },
  { value: 'out', label: 'Outgoing', firstDir: 'desc' },
  { value: 'inspeed', label: 'Incoming speed', firstDir: 'desc' },
  { value: 'outspeed', label: 'Outgoing speed', firstDir: 'desc' },
  { value: 'files', label: 'Files', firstDir: 'desc' },
];

// A speed that is 0 or missing means "no speed data", not "0 KB/s".
function SpeedLine({ kbs, median }: { kbs?: number; median: number }) {
  const v = kbs || 0;
  return <span className="sd-cell-sub" style={v > 0 ? { color: speedColor(v, median), fontWeight: 'var(--fw-bold)' } : undefined} title={v > 0 ? 'Average speed' : 'No speed data'}>{v > 0 ? formatSpeed(v) : '—'}</span>;
}

// All sites at a glance: a sortable table on desktop, cards on phones. A click
// (or Enter) opens the site's details.
export function SitesOverview({ sites, totals, sort, onSort, colorOf, inSpeedMedian, outSpeedMedian, onOpen, focusRef }: {
  sites: RaceSiteStats[];
  totals: StatsTotals;
  sort: SortState;
  onSort: (key: string, firstDir?: SortDir) => void;
  colorOf: (name: string) => string;
  inSpeedMedian: number;
  outSpeedMedian: number;
  onOpen: (name: string) => void;
  focusRef: (name: string, node: HTMLElement | null) => void;
}) {
  // Eight columns need about 790 px of table; below that, cards read better than a sideways scroll.
  const isDesktop = useMediaQuery('(min-width: 70em)', false, { getInitialValueInEffect: false });
  const rowLight = useRowLight();

  const sorted = useMemo(() => {
    const copy = [...sites];
    copy.sort((a, b) => {
      const av = siteSortValue(a, sort.key), bv = siteSortValue(b, sort.key);
      const c = typeof av === 'string' && typeof bv === 'string' ? av.localeCompare(bv) : (av as number) - (bv as number);
      return sort.dir === 'asc' ? c : -c;
    });
    return copy;
  }, [sites, sort]);

  const maxTotal = useMemo(() => sites.reduce((m, s) => Math.max(m, s.inBytes + s.outBytes), 0), [sites]);
  const share = (bytes: number) => (totals.totalBytes > 0 ? (bytes / totals.totalBytes) * 100 : 0);
  const shareText = (bytes: number) => {
    const p = share(bytes);
    return p >= 0.1 ? `${p.toFixed(p < 10 ? 1 : 0)}%` : '';
  };

  return (
    <Card withBorder radius="md" p={0} className="vision-card no-lift cb-sticky-card">
      <Group justify="space-between" align="center" p="md" pb="xs" wrap="wrap" gap="sm">
        <Group gap={6} align="center">
          <Title order={4}>Sites Overview</Title>
          <SpeedInfo extra={`Ratio = incoming / outgoing. ${RATIO_LEGEND}`} />
        </Group>
        {isDesktop ? (
          <Text size="xs" c="dimmed">Click a column to sort</Text>
        ) : (
          <Group gap={6} wrap="nowrap">
            <Select
              aria-label="Sort sites by"
              size="xs"
              w={170}
              allowDeselect={false}
              data={SORT_OPTIONS.map(({ value, label }) => ({ value, label }))}
              value={sort.key}
              onChange={(v) => {
                const opt = SORT_OPTIONS.find((o) => o.value === v);
                if (opt) onSort(opt.value, opt.firstDir);
              }}
            />
            <ActionIcon
              variant="default" size="lg"
              aria-label={sort.dir === 'asc' ? 'Ascending, switch to descending' : 'Descending, switch to ascending'}
              onClick={() => onSort(sort.key)}
            >
              {sort.dir === 'asc' ? <IconSortAscending size={16} /> : <IconSortDescending size={16} />}
            </ActionIcon>
          </Group>
        )}
      </Group>

      {sorted.length === 0 ? (
        <Text size="sm" c="dimmed" ta="center" py="lg">No transfers in this period. Try a longer one.</Text>
      ) : !isDesktop ? (
        <SiteCards
          sites={sorted} totalBytes={totals.totalBytes} colorOf={colorOf}
          inSpeedMedian={inSpeedMedian} outSpeedMedian={outSpeedMedian} onOpen={onOpen} focusRef={focusRef}
        />
      ) : (
        <Box className="cb-sticky-wrap">
          <Table className="sd-table" highlightOnHover verticalSpacing="xs" horizontalSpacing="sm" stickyHeader stickyHeaderOffset="var(--app-shell-header-height, 0px)" styles={{ th: { borderBottom: '1px solid var(--glass-border)' } }}>
            <Table.Thead>
              <Table.Tr>
                <SortableTh label="Site" columnKey="name" sort={sort} onSort={onSort} firstDir="asc" />
                <SortableTh label="Total" columnKey="total" sort={sort} onSort={onSort} align="right" />
                <SortableTh label="Ratio" columnKey="ratio" sort={sort} onSort={onSort} align="right" firstDir="asc" />
                <SortableTh label="Incoming" columnKey="in" sort={sort} onSort={onSort} align="right" sub={{ label: 'Avg speed', columnKey: 'inspeed' }} />
                <SortableTh label="Outgoing" columnKey="out" sort={sort} onSort={onSort} align="right" sub={{ label: 'Avg speed', columnKey: 'outspeed' }} />
                <SortableTh label="Files in/out" columnKey="files" sort={sort} onSort={onSort} align="right" />
              </Table.Tr>
            </Table.Thead>
            <Table.Tbody>
              {sorted.map((s) => {
                const total = s.inBytes + s.outBytes;
                const ratio = getRatioMeta(s.inBytes, s.outBytes);
                return (
                  <Table.Tr key={s.name} className="rl-row sd-row" style={{ cursor: 'pointer' }} onClick={() => onOpen(s.name)} {...rowLight}>
                    <Table.Td>
                      <UnstyledButton
                        type="button"
                        className="sd-site-btn"
                        aria-label={`Show details for ${s.name}`}
                        ref={(node) => focusRef(s.name, node)}
                        onClick={(event) => {
                          event.stopPropagation();
                          onOpen(s.name);
                        }}
                      >
                        <SiteChip name={s.name} color={colorOf(s.name)} />
                        <span className="sd-cue">Details <IconArrowNarrowRight size={14} aria-hidden="true" /></span>
                      </UnstyledButton>
                    </Table.Td>
                    <Table.Td>
                      <div className="sd-cell">
                        <div className="sd-cell-top">
                          <Text size="sm" fw="var(--fw-bold)" ff="monospace">{formatBytes(total)}</Text>
                          <span className="sd-hide-md"><Bar value={total} max={maxTotal} color={PALETTE.volume} /></span>
                        </div>
                        <span className="sd-cell-sub">{shareText(total) || '—'}</span>
                      </div>
                    </Table.Td>
                    <Table.Td style={{ textAlign: 'right' }}>
                      <Text size="sm" fw={600} ff="monospace" style={{ color: ratio.color }}>{ratio.label}</Text>
                    </Table.Td>
                    <Table.Td>
                      <div className="sd-cell">
                        <Text size="sm" fw={600} ff="monospace" style={{ color: IN_COLOR }}>{formatBytes(s.inBytes)}</Text>
                        <SpeedLine kbs={s.inAvgSpeedKBs} median={inSpeedMedian} />
                      </div>
                    </Table.Td>
                    <Table.Td>
                      <div className="sd-cell">
                        <Text size="sm" fw={600} ff="monospace" style={{ color: OUT_COLOR }}>{formatBytes(s.outBytes)}</Text>
                        <SpeedLine kbs={s.outAvgSpeedKBs} median={outSpeedMedian} />
                      </div>
                    </Table.Td>
                    <Table.Td style={{ textAlign: 'right' }}>
                      <Text size="sm" c="dimmed" ff="monospace">{s.inFiles.toLocaleString()}/{s.outFiles.toLocaleString()}</Text>
                    </Table.Td>
                  </Table.Tr>
                );
              })}
            </Table.Tbody>
            <Table.Tfoot>
              <Table.Tr className="rl-total-row">
                <Table.Td>
                  <Group gap={8} wrap="nowrap">
                    <Box style={{ width: 3, height: 18, borderRadius: 2, background: 'var(--primary-light)' }} />
                    <Text size="sm" fw="var(--fw-heavy)" tt="uppercase" style={{ letterSpacing: '0.1em' }}>Total</Text>
                    <Text size="xs" c="dimmed">{sorted.length} {sorted.length === 1 ? 'site' : 'sites'}</Text>
                  </Group>
                </Table.Td>
                {/* Each transfer is in at one site and out at another: the volume counts it once, a ratio would always be 1. */}
                <Table.Td>
                  <div className="sd-cell">
                    <Text size="sm" fw="var(--fw-heavy)" ff="monospace">{formatBytes(totals.transferredBytes)}</Text>
                    <span className="sd-cell-sub">transferred</span>
                  </div>
                </Table.Td>
                <Table.Td />
                <Table.Td><div className="sd-cell"><Text size="sm" fw="var(--fw-heavy)" ff="monospace" style={{ color: IN_COLOR }}>{formatBytes(totals.totalInBytes)}</Text></div></Table.Td>
                <Table.Td><div className="sd-cell"><Text size="sm" fw="var(--fw-heavy)" ff="monospace" style={{ color: OUT_COLOR }}>{formatBytes(totals.totalOutBytes)}</Text></div></Table.Td>
                <Table.Td style={{ textAlign: 'right' }}><Text size="sm" fw="var(--fw-bold)" c="dimmed" ff="monospace">{totals.totalInFiles.toLocaleString()}/{totals.totalOutFiles.toLocaleString()}</Text></Table.Td>
              </Table.Tr>
            </Table.Tfoot>
          </Table>
        </Box>
      )}
    </Card>
  );
}
