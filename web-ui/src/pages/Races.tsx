import { PageHeader } from '../components/PageHeader';
import {
  Accordion, Alert, Anchor, Badge, Button, Card, Group, Loader, MultiSelect, Select, Stack, Switch, Table, Text,
  TextInput, Title, UnstyledButton,
} from '@mantine/core';
import { useDebouncedValue } from '@mantine/hooks';
import { IconArrowLeft, IconChevronDown, IconChevronUp, IconRefresh, IconSearch } from '@tabler/icons-react';
import { useQuery } from '@tanstack/react-query';
import { useState } from 'react';
import { Link, useParams, useSearchParams } from 'react-router-dom';
import { fetchRaceReleases, fetchRaceSections, fetchRaceTransfers, fetchRecentTransfers, type RaceRelease, type RaceTransfer } from './_races/raceApi';

const periods = [
  { value: 'all', label: 'All history', seconds: 0 },
  { value: '3h', label: 'Last 3 hours', seconds: 3 * 3600 },
  { value: '24h', label: 'Last 24 hours', seconds: 24 * 3600 },
  { value: '7d', label: 'Last 7 days', seconds: 7 * 86400 },
];

const raceRefreshInterval = 30_000;
const longNameStyle = { overflowWrap: 'anywhere' } as const;

function formatBytes(bytes: number) {
  const units = ['B', 'KiB', 'MiB', 'GiB', 'TiB'];
  let value = bytes;
  let unit = 0;
  while (Math.abs(value) >= 1024 && unit < units.length - 1) {
    value /= 1024;
    unit++;
  }
  return `${value.toLocaleString(undefined, { maximumFractionDigits: unit === 0 ? 0 : 2 })} ${units[unit]}`;
}

function formatTime(seconds: number) {
  return seconds ? new Date(seconds * 1000).toLocaleString() : '—';
}

function formatSpan(start: number, end: number) {
  if (!start || !end) return '—';
  const seconds = Math.max(0, end - start);
  const hours = Math.floor(seconds / 3600);
  const minutes = Math.floor((seconds % 3600) / 60);
  return [hours && `${hours}h`, minutes && `${minutes}m`, `${seconds % 60}s`].filter(Boolean).join(' ');
}

function PageControls({ page, hasMore, fetching, onPage }: {
  page: number; hasMore?: boolean; fetching: boolean; onPage: (page: number) => void;
}) {
  if (page === 1 && !hasMore) return null;
  return (
    <Group justify="flex-end">
      <Button size="xs" variant="light" disabled={page === 1 || fetching} onClick={() => onPage(page - 1)}>
        Previous
      </Button>
      <Text size="sm">Page {page}</Text>
      <Button size="xs" variant="light" disabled={!hasMore || fetching} onClick={() => onPage(page + 1)}>
        Next
      </Button>
    </Group>
  );
}

function QueryStatus({ loading, error, empty, emptyLabel, retry }: {
  loading: boolean; error: Error | null; empty: boolean; emptyLabel: string; retry: () => void;
}) {
  if (loading) return <Group justify="center" p="md"><Loader size="sm" aria-label="Loading races" /></Group>;
  if (error) {
    return (
      <Alert color="red" title="Race history could not be loaded">
        <Group justify="space-between">
          <Text size="sm">{error.message}</Text>
          <Button size="xs" variant="light" onClick={retry}>Retry</Button>
        </Group>
      </Alert>
    );
  }
  if (empty) return <Text size="sm" c="dimmed" p="md">{emptyLabel}</Text>;
  return null;
}

function useTableSort<Row extends object>(initial: keyof Row) {
  const [sort, setSort] = useState<{ key: keyof Row; descending: boolean }>({ key: initial, descending: true });

  const sortPage = (rows: Row[]) => [...rows].sort((a, b) => {
    const left = a[sort.key];
    const right = b[sort.key];
    const order = typeof left === 'number' && typeof right === 'number'
      ? left - right : String(left).localeCompare(String(right));
    return sort.descending ? -order : order;
  });

  const heading = (key: keyof Row, label: string, right = false) => (
    <Table.Th ta={right ? 'right' : undefined}
      aria-sort={sort.key === key ? (sort.descending ? 'descending' : 'ascending') : undefined}>
      <UnstyledButton onClick={() => setSort({
        key, descending: sort.key === key ? !sort.descending : typeof key === 'string' && key.endsWith('Unix'),
      })}>
        <Group gap={4} justify={right ? 'flex-end' : 'flex-start'} wrap="nowrap">
          {label}
          {sort.key === key && (sort.descending ? <IconChevronDown size={12} /> : <IconChevronUp size={12} />)}
        </Group>
      </UnstyledButton>
    </Table.Th>
  );

  return { sortPage, heading };
}

function TransferTable({ transfers, releaseHref }: {
  transfers: RaceTransfer[]; releaseHref?: (release: string) => string;
}) {
  const { sortPage, heading } = useTableSort<RaceTransfer>('TsUnix');

  return (
    <Table.ScrollContainer minWidth={650} maxHeight="65vh">
      <Table striped highlightOnHover stickyHeader fz="xs" verticalSpacing={5}>
        <Table.Thead>
          <Table.Tr>
            {releaseHref && heading('Release', 'Release')}
            {heading('TsUnix', 'Recorded')}
            {heading('SrcSite', 'Source')}
            {heading('DstSite', 'Destination')}
            {heading('Section', 'Section')}
            {heading('FileName', 'File')}
            {heading('SizeBytes', 'Size', true)}
          </Table.Tr>
        </Table.Thead>
        <Table.Tbody>
          {sortPage(transfers).map((transfer) => (
            <Table.Tr key={transfer.Id}>
              {releaseHref && (
                <Table.Td style={longNameStyle}>
                  <Anchor size="xs" component={Link} to={releaseHref(transfer.Release)}>{transfer.Release}</Anchor>
                </Table.Td>
              )}
              <Table.Td style={{ whiteSpace: 'nowrap' }}>{formatTime(transfer.TsUnix)}</Table.Td>
              <Table.Td>{transfer.SrcSite || 'Unknown'}</Table.Td>
              <Table.Td>{transfer.DstSite || 'Unknown'}</Table.Td>
              <Table.Td>{transfer.Section || '—'}</Table.Td>
              <Table.Td style={longNameStyle}>{transfer.FileName}</Table.Td>
              <Table.Td ta="right" style={{ whiteSpace: 'nowrap' }}>{formatBytes(transfer.SizeBytes)}</Table.Td>
            </Table.Tr>
          ))}
        </Table.Tbody>
      </Table>
    </Table.ScrollContainer>
  );
}

function RaceHistory({ autoRefresh }: { autoRefresh: boolean }) {
  const [params, setParams] = useSearchParams();
  const period = periods.find((option) => option.value === params.get('period')) ?? periods[0];
  const search = params.get('q') ?? '';
  const sections = (params.get('sections') ?? '').split(',').filter(Boolean);
  const sectionsParam = sections.join(',');
  const page = Math.max(1, Math.min(2147483647, Math.trunc(Number(params.get('page'))) || 1));
  const [debouncedSearch] = useDebouncedValue(search.trim(), 250);
  const [activityOpen, setActivityOpen] = useState(false);
  const { sortPage, heading } = useTableSort<RaceRelease>('LatestTsUnix');

  const updateFilter = (key: string, value: string) => {
    const next = new URLSearchParams(params);
    if (value) next.set(key, value);
    else next.delete(key);
    if (key !== 'page') next.delete('page');
    setParams(next, { replace: true });
  };

  const releases = useQuery({
    queryKey: ['race-releases', period.value, sectionsParam, debouncedSearch, page],
    enabled: debouncedSearch === search.trim(),
    queryFn: ({ signal }) => fetchRaceReleases(
      page, period.seconds, debouncedSearch, sectionsParam, signal,
    ),
    refetchInterval: autoRefresh ? raceRefreshInterval : false,
    refetchOnWindowFocus: false,
  });
  const knownSections = useQuery({
    queryKey: ['race-sections'],
    queryFn: ({ signal }) => fetchRaceSections(signal),
    staleTime: 60_000,
  });
  const recent = useQuery({
    queryKey: ['recent-race-transfers'],
    enabled: activityOpen,
    queryFn: ({ signal }) => fetchRecentTransfers(signal),
    refetchInterval: autoRefresh ? raceRefreshInterval : false,
    refetchOnWindowFocus: false,
  });

  const releaseItems = releases.data?.items ?? [];
  const sectionOptions = [...new Set([...sections, ...(knownSections.data ?? []), ...(releases.data?.sections ?? [])])].sort();
  const suffix = params.size ? `?${params.toString()}` : '';
  const releaseHref = (release: string) => `/races/${encodeURIComponent(release)}${suffix}`;
  const refreshing = releases.isFetching || recent.isFetching;

  return (
    <Stack gap="md">
      <Group align="end">
        <Select label="Period" data={periods} value={period.value} onChange={(value) => updateFilter('period', value ?? '')}
          allowDeselect={false} w={150} />
        <TextInput label="Search releases" placeholder="Release name" leftSection={<IconSearch size={16} />}
          value={search} onChange={(event) => updateFilter('q', event.currentTarget.value)}
          style={{ flex: '1 1 200px' }} />
        <MultiSelect label="Sections" placeholder={sections.length ? undefined : 'All sections'} searchable clearable
          data={sectionOptions} value={sections} onChange={(values) => updateFilter('sections', values.join(','))}
          style={{ flex: '1 1 180px' }} />
        <Button variant="light" leftSection={<IconRefresh size={16} />} loading={refreshing} onClick={() => {
          void releases.refetch();
          if (activityOpen) void recent.refetch();
        }}>Refresh</Button>
      </Group>

      <Card withBorder radius="md" p={0}>
        <QueryStatus loading={releases.isLoading || debouncedSearch !== search.trim()} error={releases.error}
          empty={!releaseItems.length} emptyLabel="No releases match these filters."
          retry={() => void releases.refetch()} />
        {debouncedSearch === search.trim() && releaseItems.length > 0 && (
          <Table.ScrollContainer minWidth={640} maxHeight="65vh">
            <Table striped highlightOnHover stickyHeader fz="xs" verticalSpacing={5}>
              <Table.Thead>
                <Table.Tr>
                  {heading('Release', 'Release')}
                  {heading('Section', 'Section')}
                  {heading('LatestTsUnix', 'Last recorded')}
                  {heading('EarliestTsUnix', 'First recorded')}
                  <Table.Th>Recorded span</Table.Th>
                  {heading('TransferCount', 'Transfers', true)}
                  {heading('SumSizeBytes', 'Transferred', true)}
                </Table.Tr>
              </Table.Thead>
              <Table.Tbody>
                {sortPage(releaseItems).map((release) => (
                  <Table.Tr key={release.Release}>
                    <Table.Td style={longNameStyle}>
                      <Anchor fw={600} size="xs" component={Link} to={releaseHref(release.Release)}>
                        {release.Release}
                      </Anchor>
                    </Table.Td>
                    <Table.Td>{release.Section ? (
                    <Group gap={4} wrap="wrap">
                      {[...new Set(release.Section.split(','))].sort().map((name) => (
                        <Badge key={name} variant="light" size="xs">{name}</Badge>
                      ))}
                    </Group>
                  ) : '—'}</Table.Td>
                    <Table.Td style={{ whiteSpace: 'nowrap' }}>{formatTime(release.LatestTsUnix)}</Table.Td>
                    <Table.Td style={{ whiteSpace: 'nowrap' }}>{formatTime(release.EarliestTsUnix)}</Table.Td>
                    <Table.Td style={{ whiteSpace: 'nowrap' }}>{formatSpan(release.EarliestTsUnix, release.LatestTsUnix)}</Table.Td>
                    <Table.Td ta="right">{release.TransferCount.toLocaleString()}</Table.Td>
                    <Table.Td ta="right" style={{ whiteSpace: 'nowrap' }}>{formatBytes(release.SumSizeBytes)}</Table.Td>
                  </Table.Tr>
                ))}
              </Table.Tbody>
            </Table>
          </Table.ScrollContainer>
        )}
      </Card>
      <PageControls page={page} hasMore={releases.data?.hasMore} fetching={refreshing || debouncedSearch !== search.trim()}
        onPage={(newPage) => updateFilter('page', newPage === 1 ? '' : String(newPage))} />

      <Accordion variant="contained" value={activityOpen ? 'recent' : null} onChange={(value) => setActivityOpen(value === 'recent')}>
        <Accordion.Item value="recent">
          <Accordion.Control>Recent activity</Accordion.Control>
          <Accordion.Panel>
            <QueryStatus loading={recent.isLoading} error={recent.error} empty={!recent.data?.items.length}
              emptyLabel="No recent transfers." retry={() => void recent.refetch()} />
            {!!recent.data?.items.length && <TransferTable transfers={recent.data.items}
              releaseHref={(release) => `/races/${encodeURIComponent(release)}`} />}
          </Accordion.Panel>
        </Accordion.Item>
      </Accordion>
    </Stack>
  );
}

function RaceDetails({ release, autoRefresh }: { release: string; autoRefresh: boolean }) {
  const [params] = useSearchParams();
  const [search, setSearch] = useState('');
  const [destination, setDestination] = useState<string | null>(null);
  const [page, setPage] = useState(1);
  const [debouncedSearch] = useDebouncedValue(search.trim(), 250);
  const linkedSections = params.get('sections') ?? '';
  const [onlyLinkedSections, setOnlyLinkedSections] = useState(true);
  const sections = onlyLinkedSections ? linkedSections : '';
  const transfers = useQuery({
    queryKey: ['race-details', release, sections, debouncedSearch, destination, page],
    enabled: debouncedSearch === search.trim(),
    queryFn: ({ signal }) => fetchRaceTransfers(release, page, sections, debouncedSearch, destination ?? '', signal),
    placeholderData: (previous, query) => query?.queryKey[1] === release && query.queryKey[2] === sections && previous
      ? { ...previous, items: [], hasMore: false }
      : undefined,
    refetchInterval: autoRefresh ? raceRefreshInterval : false,
    refetchOnWindowFocus: false,
  });
  const sites = transfers.data?.sites ?? [];
  const items = transfers.data?.items ?? [];

  return (
    <Stack gap="md">
      <Group justify="space-between">
        <Button component={Link} to={params.size ? `/races?${params.toString()}` : '/races'}
          leftSection={<IconArrowLeft size={16} />} variant="light">Back to releases</Button>
        <Button variant="light" leftSection={<IconRefresh size={16} />} loading={transfers.isFetching}
          onClick={() => void transfers.refetch()}>Refresh</Button>
      </Group>
      <Title order={3} style={longNameStyle}>{release}</Title>
      <Group align="end">
        <TextInput label="Search transfers" placeholder="File, site or section" leftSection={<IconSearch size={16} />}
          value={search} onChange={(event) => { setSearch(event.currentTarget.value); setPage(1); }}
          style={{ flex: '1 1 200px' }} />
        <Select label="Receiving site" placeholder="All sites" searchable clearable value={destination}
          data={sites.map((site) => ({
            value: site.Site,
            label: `${site.Site} · ${formatBytes(site.SumSizeBytes)} · ${site.TransferCount.toLocaleString()} transfers`,
          }))}
          onChange={(value) => { setDestination(value); setPage(1); }} style={{ flex: '1 1 260px' }} />
        {linkedSections && (
          <Switch mb="xs" label={`Only ${linkedSections.split(',').join(', ')}`} checked={onlyLinkedSections}
            onChange={(event) => { setOnlyLinkedSections(event.currentTarget.checked); setDestination(null); setPage(1); }} />
        )}
      </Group>
      <Card withBorder radius="md" p={0}>
        <QueryStatus loading={transfers.isLoading || transfers.isPlaceholderData || debouncedSearch !== search.trim()} error={transfers.error}
          empty={!items.length} emptyLabel="No transfers match these filters." retry={() => void transfers.refetch()} />
        {debouncedSearch === search.trim() && items.length > 0 && <TransferTable transfers={items} />}
      </Card>
      <PageControls page={page} hasMore={transfers.data?.hasMore}
        fetching={transfers.isFetching || debouncedSearch !== search.trim()} onPage={setPage} />
    </Stack>
  );
}

export function Races() {
  const { releaseName } = useParams<{ releaseName?: string }>();
  const [autoRefresh, setAutoRefresh] = useState(true);

  return (
    <Stack gap="md">
      <PageHeader tab="races" title="Races" actions={(
        <Switch label="Auto-refresh (30s)" checked={autoRefresh}
          onChange={(event) => setAutoRefresh(event.currentTarget.checked)} />
      )} />
      {releaseName ? <RaceDetails key={releaseName} release={releaseName} autoRefresh={autoRefresh} />
        : <RaceHistory autoRefresh={autoRefresh} />}
    </Stack>
  );
}
