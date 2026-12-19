import { useMemo, useState } from 'react';
import { Alert, Button, Card, Group, Paper, Select, Stack, Table, Text, Tooltip } from '@mantine/core';
import { IconAlertCircle, IconArrowLeft, IconArrowNarrowRight, IconArrowsLeftRight, IconBolt, IconClock, IconDatabase, IconRefresh, IconRoute } from '@tabler/icons-react';
import { formatBytes, formatDateTime, formatSpeed } from '../_shared/format';
import { SortableTh } from '../_shared/SortableTh';
import { SpeedInfo } from '../_shared/SpeedInfo';
import { StatsSkeleton } from '../_shared/StatsSkeleton';
import type { SortDir, SortState } from '../_shared/sortA11y';
import { GLASS_TOOLTIP_STYLES } from '../../components/tooltip';
import { useIsDesktop } from '../_shared/useIsDesktop';
import { useRowLight } from '../_shared/useRowLight';
import { filterTransfers, releaseHero, sortTransfers, transferSpeedReference, type RankingSide } from './raceAggregate';
import { formatFull, formatOffset, formatSpan } from './raceFormat';
import { SectionBadge, SiteFlow, SizeCell, SpeedCell } from './RaceCells';
import { TransferControls } from './RaceControls';
import { speedTone } from './raceSpeed';
import { NO_TRANSFER_FILTERS, type TransferFilters } from './raceTypes';
import { SiteRanking } from './SiteRanking';
import { RaceSitesContext } from './raceContext';
import { useReleaseTransfers } from './useRaceData';
import { useSiteColorMap } from '../_shared/useSiteColors';
import '../_shared/RowLight.css';
import './Races.css';
import '../_shared/stickyTable.css';

const TRANSFER_STEP = 100;

// The cards have no column heads, so a select offers the same sorting.
const CARD_SORTS: { value: string; label: string; dir: SortDir }[] = [
  { value: 'time', label: 'In order of time', dir: 'asc' },
  { value: 'size', label: 'Largest first', dir: 'desc' },
  { value: 'speed', label: 'Fastest first', dir: 'desc' },
  { value: 'src', label: 'Source (A–Z)', dir: 'asc' },
  { value: 'dst', label: 'Destination (A–Z)', dir: 'asc' },
  { value: 'file', label: 'File (A–Z)', dir: 'asc' },
];

const uniqueSorted = (values: (string | undefined)[]) =>
  Array.from(new Set(values.map((v) => (v || '').trim()).filter(Boolean))).sort((a, b) => a.localeCompare(b));

// One release: header figures, the per-site finishing order and every logged
// transfer. Filters and search start fresh for each release (the parent keys
// this component by release name).
export function ReleaseView({ release, onBack, autoRefresh }: {
  release: string; onBack: () => void; autoRefresh: boolean;
}) {
  const isDesktop = useIsDesktop();
  const rowLight = useRowLight();
  const { lines, isLoading, error, refetch, isFetching, hasNextPage, fetchNextPage, isFetchingNextPage } =
    useReleaseTransfers({ release, autoRefresh });
  const [filters, setFilters] = useState<TransferFilters>(NO_TRANSFER_FILTERS);
  const [query, setQuery] = useState('');
  const [sort, setSort] = useState<SortState>({ key: 'time', dir: 'asc' });
  const onSort = (key: string, firstDir: SortDir = 'desc') =>
    setSort((p) => (p.key === key ? { key, dir: p.dir === 'asc' ? 'desc' : 'asc' } : { key, dir: firstDir }));
  const updateFilters = (next: Partial<TransferFilters>) => setFilters((p) => ({ ...p, ...next }));

  const all = useMemo(() => releaseHero(lines), [lines]);
  const raceStart = all.earliest;
  // Colours and the speed filter compare with the typical speed of the whole
  // release, so they do not shift while filtering.
  const reference = useMemo(() => transferSpeedReference(lines), [lines]);
  const filtered = useMemo(() => filterTransfers(lines, filters, query, reference), [lines, filters, query, reference]);
  const shown = useMemo(() => sortTransfers(filtered, sort), [filtered, sort]);
  // Big releases log hundreds of transfers: the first ones show, the rest on request.
  const [limit, setLimit] = useState(TRANSFER_STEP);
  const visible = shown.length > limit ? shown.slice(0, limit) : shown;
  const hidden = shown.length - visible.length;
  const hero = useMemo(() => releaseHero(filtered), [filtered]);
  const narrowed = filtered.length !== lines.length;
  const maxSize = Math.max(0, ...filtered.map((l) => l.SizeBytes || 0));
  const srcOptions = useMemo(() => uniqueSorted(lines.map((l) => l.SrcSite)), [lines]);
  const dstOptions = useMemo(() => uniqueSorted(lines.map((l) => l.DstSite)), [lines]);
  // The same colour per site as in Stats DB (assigned over all configured sites).
  const siteNames = useMemo(() => [...srcOptions, ...dstOptions], [srcOptions, dstOptions]);
  const colors = useSiteColorMap(siteNames);
  const sites = useMemo(() => ({ colors }), [colors]);

  const togglePick = (side: RankingSide, site: string) => {
    const list = filters[side];
    updateFilters({ [side]: list.includes(site) ? list.filter((s) => s !== site) : [...list, site] });
  };

  const back = (
    <Button variant="light" leftSection={<IconArrowLeft size="1rem" />} onClick={onBack}>All releases</Button>
  );

  if (isLoading) return <Stack gap="md">{back}<StatsSkeleton /></Stack>;
  if (error) {
    return (
      <Stack gap="md" align="flex-start">
        {back}
        <Alert icon={<IconAlertCircle size="1rem" />} title="Transfers could not be loaded" color="red" w="100%">
          <Stack gap="xs" align="flex-start">
            <span>{error instanceof Error ? error.message : 'Unknown error'}</span>
            <Button size="xs" variant="default" leftSection={<IconRefresh size={14} />} loading={isFetching} onClick={() => refetch()}>Retry</Button>
          </Stack>
        </Alert>
      </Stack>
    );
  }
  if (!lines.length) {
    return (
      <Stack gap="md" align="flex-start">
        {back}
        <Card className="vision-card" radius="md" p="xl" w="100%"><Text c="dimmed" ta="center" size="sm">No transfers are recorded for this release.</Text></Card>
      </Stack>
    );
  }

  // The recorded release size when nothing is filtered, else the volume of the shown transfers.
  const size = !narrowed && all.authSize > 0 ? all.authSize : hero.volume;
  const avgTone = hero.speed.samples > 0 ? speedTone(hero.speed.avg, reference) ?? 'fast' : null;
  const time = (ts?: number) => (
    <Tooltip label={formatFull(ts)} withArrow styles={GLASS_TOOLTIP_STYLES}>
      <span className="ra-num ra-dim">{formatOffset((ts || 0) - raceStart)}</span>
    </Tooltip>
  );

  return (
    <RaceSitesContext.Provider value={sites}>
    <Stack gap="md">
      <Group justify="space-between" align="center" gap="sm">
        {back}
        {hasNextPage && <Text size="xs" c="dimmed">More transfers on the server; figures cover the loaded ones.</Text>}
      </Group>

      <Paper className="vision-card" p="md" radius="md">
        <div className="ra-hero">
          <SectionBadge section={all.section} />
          <span className="ra-hero-item"><IconArrowsLeftRight size={16} className="ra-ico" data-c="green" /><b className="ra-num">{hero.count.toLocaleString()}</b> {narrowed ? `of ${lines.length.toLocaleString()} ` : ''}transfers</span>
          <span className="ra-hero-item"><IconDatabase size={16} className="ra-ico" data-c="violet" /><b className="ra-num" data-tone="size">{formatBytes(size)}</b>{!narrowed && all.authSize > 0 ? ' release' : ''}</span>
          <span className="ra-hero-item"><IconRoute size={16} className="ra-ico" data-c="cyan" /><b className="ra-num">{hero.srcCount}</b><IconArrowNarrowRight size={14} aria-label="to" /><b className="ra-num">{hero.dstCount}</b> sites</span>
          {avgTone && (
            <span className="ra-hero-item">
              <IconBolt size={16} className="ra-ico" data-c="green" />
              <b className="ra-num" data-tone={avgTone}>{formatSpeed(hero.speed.avg)}</b> avg <SpeedInfo />
            </span>
          )}
          {hero.earliest > 0 && (
            <Tooltip label={`${formatFull(hero.earliest)} → ${formatFull(hero.latest)}`} withArrow styles={GLASS_TOOLTIP_STYLES}>
              <span className="ra-hero-item ra-hero-end">
                <IconClock size={16} className="ra-ico" data-c="amber" />
                {formatDateTime(hero.earliest * 1000, true)}
                {hero.latest > hero.earliest && <b className="ra-num">· {formatSpan(hero.latest - hero.earliest)}</b>}
              </span>
            </Tooltip>
          )}
        </div>
      </Paper>

      <SiteRanking lines={lines} raceStart={raceStart} onPick={togglePick} picked={{ dst: filters.dst, src: filters.src }} />

      <TransferControls
        query={query} onQuery={setQuery} filters={filters} onFilters={updateFilters}
        srcOptions={srcOptions} dstOptions={dstOptions}
      />

      {!shown.length ? (
        <Card className="vision-card" radius="md" p="xl"><Text c="dimmed" ta="center" size="sm">No transfer matches the filters.</Text></Card>
      ) : isDesktop ? (
        <Card className="vision-card cb-sticky-card" radius="md" p={0}>
          <div className="cb-sticky-wrap">
            <Table className="ra-table" verticalSpacing="xs" horizontalSpacing="sm" stickyHeader stickyHeaderOffset="var(--app-shell-header-height, 0px)">
              <Table.Thead>
                <Table.Tr>
                  <SortableTh label="Time" columnKey="time" sort={sort} onSort={onSort} firstDir="asc" />
                  <SortableTh label="Route" sortLabel="source" columnKey="src" sort={sort} onSort={onSort} firstDir="asc" sub={{ label: 'by destination', columnKey: 'dst' }} />
                  <SortableTh label="File" columnKey="file" sort={sort} onSort={onSort} firstDir="asc" className="ra-grow" />
                  <SortableTh label="Size" columnKey="size" sort={sort} onSort={onSort} />
                  <SortableTh label="Speed" columnKey="speed" sort={sort} onSort={onSort} />
                </Table.Tr>
              </Table.Thead>
              <Table.Tbody>
                {visible.map((t) => (
                  <Table.Tr key={t.Id} className="rl-row" {...rowLight}>
                    <Table.Td>{time(t.TsUnix)}</Table.Td>
                    <Table.Td><SiteFlow src={t.SrcSite} dst={t.DstSite} /></Table.Td>
                    <Table.Td className="ra-col-file ra-grow"><span className="ra-file">{t.FileName}</span></Table.Td>
                    <Table.Td><SizeCell bytes={t.SizeBytes} max={maxSize} /></Table.Td>
                    <Table.Td><SpeedCell kbs={t.SpeedKBs} reference={reference} sizeBytes={t.SizeBytes} /></Table.Td>
                  </Table.Tr>
                ))}
              </Table.Tbody>
            </Table>
          </div>
        </Card>
      ) : (
        <Stack gap="sm">
          <Group justify="flex-end">
            <Select
              aria-label="Sort transfers" size="sm" radius="md" w={210} allowDeselect={false}
              data={CARD_SORTS.map(({ value, label }) => ({ value, label }))}
              value={sort.key}
              onChange={(v) => { const pick = CARD_SORTS.find((o) => o.value === v); if (pick) setSort({ key: pick.value, dir: pick.dir }); }}
            />
          </Group>
          <div className="ra-cards">
          {visible.map((t) => (
            <Card key={t.Id} className="vision-card ra-card" radius="md" p="sm" withBorder>
              <span className="ra-file">{t.FileName}</span>
              <div className="ra-card-meta"><SiteFlow src={t.SrcSite} dst={t.DstSite} />{time(t.TsUnix)}</div>
              <div className="ra-card-stats">
                <div><span className="ra-card-label">Size</span><SizeCell bytes={t.SizeBytes} max={maxSize} bar={false} /></div>
                <div><span className="ra-card-label">Speed</span><SpeedCell kbs={t.SpeedKBs} reference={reference} sizeBytes={t.SizeBytes} bar={false} /></div>
              </div>
            </Card>
          ))}
          </div>
        </Stack>
      )}

      {hidden > 0 ? (
        <Group justify="center" gap="sm">
          <Button variant="light" className="load-more-glow-btn" onClick={() => setLimit((n) => n + TRANSFER_STEP)}>
            Show {Math.min(TRANSFER_STEP, hidden)} more
          </Button>
          {hidden > TRANSFER_STEP && (
            <Button variant="subtle" color="gray" onClick={() => setLimit(Number.POSITIVE_INFINITY)}>Show all {shown.length.toLocaleString()}</Button>
          )}
        </Group>
      ) : hasNextPage && (
        <Group justify="center">
          <Button variant="light" className="load-more-glow-btn" loading={isFetchingNextPage} onClick={() => fetchNextPage()}>Load more transfers</Button>
        </Group>
      )}
    </Stack>
    </RaceSitesContext.Provider>
  );
}
