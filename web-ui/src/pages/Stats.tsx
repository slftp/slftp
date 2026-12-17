import { PageHeader } from '../components/PageHeader';
import {
  ActionIcon, Alert, Anchor, Badge, Button, Card, Group, Loader, Progress, SegmentedControl,
  Select, SimpleGrid, Stack, Switch, Table, Text, Title, UnstyledButton,
} from '@mantine/core';
import { IconAlertCircle, IconArrowLeft, IconChevronDown, IconChevronUp, IconRefresh, IconSelector } from '@tabler/icons-react';
import { useQuery } from '@tanstack/react-query';
import { useState } from 'react';
import { Link, useSearchParams } from 'react-router-dom';
import { apiClient } from '../api/client';

const PERIODS = [
  { value: 'DAY', label: 'Day' },
  { value: 'MONTH', label: 'Month' },
  { value: 'YEAR', label: 'Year' },
] as const;

type Period = typeof PERIODS[number]['value'];

type RaceDirEntry = {
  site: string;
  bytes: number;
  files: number;
};

type RaceSiteStats = {
  name: string;
  inBytes: number;
  outBytes: number;
  inFiles: number;
  outFiles: number;
  inBySite?: RaceDirEntry[];
  outBySite?: RaceDirEntry[];
};

type RaceStatsResponse = {
  enabled: boolean;
  site: string;
  period: Period;
  detailed: boolean;
  error?: string;
  sites?: RaceSiteStats[];
};

type Traffic = Pick<RaceSiteStats, 'inBytes' | 'outBytes' | 'inFiles' | 'outFiles'>;
type TrafficRow = Traffic & { name: string };
type SortKey = 'name' | 'total' | 'inBytes' | 'outBytes' | 'inFiles' | 'outFiles';

const EMPTY_TRAFFIC: Traffic = { inBytes: 0, outBytes: 0, inFiles: 0, outFiles: 0 };
const IN_COLOR = 'red';
const OUT_COLOR = 'teal';
const bytesFor = ({ inBytes, outBytes }: Traffic) => inBytes + outBytes;
const periodLabel = (period: Period) => PERIODS.find((option) => option.value === period)?.label ?? 'Day';
const siteKey = (name: string) => name.trim().toUpperCase();

function formatBytes(n: number) {
  const units = ['B', 'KB', 'MB', 'GB', 'TB', 'PB'];
  let unitIndex = 0;
  while (Math.abs(n) >= 1024 && unitIndex < units.length - 1) {
    n /= 1024;
    unitIndex += 1;
  }
  return `${n.toFixed(unitIndex === 0 ? 0 : 2)} ${units[unitIndex]}`;
}

function Ratio({ inBytes, outBytes }: Traffic) {
  const color = outBytes > inBytes ? OUT_COLOR : inBytes > outBytes ? IN_COLOR : 'gray';
  const label = outBytes > 0 ? (inBytes / outBytes).toFixed(2) : inBytes > 0 ? '∞' : '—';
  return <Badge variant="light" color={color}>{label}</Badge>;
}

function TrafficTable({ rows, detail, siteLink }: {
  rows: TrafficRow[];
  detail: boolean;
  siteLink: (name: string) => string | undefined;
}) {
  const [sort, setSort] = useState<{ key: SortKey; descending: boolean }>({ key: 'total', descending: true });
  const metric = (row: TrafficRow, key: Exclude<SortKey, 'name'>) => key === 'total' ? bytesFor(row) : row[key];
  const sorted = [...rows].sort((a, b) => {
    const order = sort.key === 'name' ? a.name.localeCompare(b.name) : metric(a, sort.key) - metric(b, sort.key);
    return (sort.descending ? -order : order) || a.name.localeCompare(b.name);
  });
  const maxTraffic = rows.reduce((max, row) => Math.max(max, bytesFor(row)), 0);
  const columns: { key: SortKey; label: string }[] = [
    { key: 'name', label: detail ? 'Peer' : 'Site' },
    { key: 'total', label: 'Total traffic' },
    { key: 'inBytes', label: 'Incoming' },
    { key: 'outBytes', label: 'Outgoing' },
    { key: 'inFiles', label: 'Files in' },
    { key: 'outFiles', label: 'Files out' },
  ];
  const numeric = { textAlign: 'right', fontVariantNumeric: 'tabular-nums', whiteSpace: 'nowrap' } as const;

  return (
    <Table.ScrollContainer minWidth={detail ? 650 : 730}>
      <Table striped highlightOnHover verticalSpacing="sm" aria-label={detail ? 'Traffic by peer' : 'Traffic by site'}>
        <Table.Thead>
          <Table.Tr>
            {columns.map(({ key, label }) => {
              const active = sort.key === key;
              const Icon = active ? (sort.descending ? IconChevronDown : IconChevronUp) : IconSelector;
              return (
                <Table.Th key={key} scope="col" style={key === 'name' ? undefined : numeric}
                  aria-sort={active ? (sort.descending ? 'descending' : 'ascending') : undefined}>
                  <UnstyledButton
                    type="button"
                    onClick={() => setSort({ key, descending: active ? !sort.descending : key !== 'name' })}
                  >
                    <Group gap={4} wrap="nowrap" component="span">
                      {label}
                      <Icon size={14} aria-hidden="true" />
                    </Group>
                  </UnstyledButton>
                </Table.Th>
              );
            })}
            {!detail && <Table.Th scope="col" style={numeric}>Ratio (in/out)</Table.Th>}
          </Table.Tr>
        </Table.Thead>
        <Table.Tbody>
          {sorted.map((row) => {
            const to = siteLink(row.name);
            return (
              <Table.Tr key={row.name}>
                <Table.Th scope="row">
                  {to ? <Anchor component={Link} to={to} fw={600}>{row.name}</Anchor> : row.name}
                </Table.Th>
                <Table.Td style={numeric}>
                  {formatBytes(bytesFor(row))}
                  {maxTraffic > 0 && (
                    <Progress.Root size="xs" mt={4} aria-hidden="true">
                      <Progress.Section value={100 * row.inBytes / maxTraffic} color={IN_COLOR} />
                      <Progress.Section value={100 * row.outBytes / maxTraffic} color={OUT_COLOR} />
                    </Progress.Root>
                  )}
                </Table.Td>
                <Table.Td style={numeric}>{formatBytes(row.inBytes)}</Table.Td>
                <Table.Td style={numeric}>{formatBytes(row.outBytes)}</Table.Td>
                <Table.Td style={numeric}>{row.inFiles.toLocaleString()}</Table.Td>
                <Table.Td style={numeric}>{row.outFiles.toLocaleString()}</Table.Td>
                {!detail && <Table.Td style={numeric}><Ratio {...row} /></Table.Td>}
              </Table.Tr>
            );
          })}
        </Table.Tbody>
      </Table>
    </Table.ScrollContainer>
  );
}

function peerTraffic({ inBySite = [], outBySite = [] }: RaceSiteStats) {
  const peers = new Map<string, TrafficRow>();
  const rowFor = (name: string) => {
    const key = siteKey(name);
    let row = peers.get(key);
    if (!row) {
      row = { name, ...EMPTY_TRAFFIC };
      peers.set(key, row);
    }
    return row;
  };
  for (const entry of inBySite) {
    const row = rowFor(entry.site);
    row.inBytes += entry.bytes;
    row.inFiles += entry.files;
  }
  for (const entry of outBySite) {
    const row = rowFor(entry.site);
    row.outBytes += entry.bytes;
    row.outFiles += entry.files;
  }
  return [...peers.values()];
}

export function Stats() {
  const [searchParams, setSearchParams] = useSearchParams();
  const site = siteKey(searchParams.get('site') ?? '') || '*';
  const period = PERIODS.find(({ value }) => value === searchParams.get('period')?.trim().toUpperCase())?.value ?? 'DAY';
  const allSites = site === '*';
  const detailed = !allSites && searchParams.get('detailed') !== '0';

  function statsParams(nextSite: string, nextPeriod: Period, nextDetailed: boolean) {
    const params = new URLSearchParams(searchParams);
    if (nextSite === '*') params.delete('site');
    else params.set('site', nextSite);
    if (nextPeriod === 'DAY') params.delete('period');
    else params.set('period', nextPeriod);
    if (nextSite !== '*' && !nextDetailed) params.set('detailed', '0');
    else params.delete('detailed');
    return params;
  }

  function sitePath(nextSite: string) {
    const params = statsParams(siteKey(nextSite), period, true).toString();
    return params ? `/stats?${params}` : '/stats';
  }

  const { data: sitesList = [] } = useQuery({
    queryKey: ['sites-for-stats'],
    queryFn: async (): Promise<string[]> => {
      const { data } = await apiClient.post('/ApiSitesService/GetSites', { Filter: '' });
      const response = Array.isArray(data?.result) ? data.result[0] : data;
      const rawSites = response?.Sites;
      try {
        const parsed: unknown = typeof rawSites === 'string' ? JSON.parse(rawSites) : rawSites;
        if (!Array.isArray(parsed)) return [];
        return parsed
          .map((s: { name?: unknown } | null) => s?.name)
          .filter((name): name is string => typeof name === 'string' && !!name.trim());
      } catch {
        return [];
      }
    },
    refetchInterval: 30000,
    refetchOnWindowFocus: false,
  });

  const raceStats = useQuery({
    queryKey: ['race-stats', site, period, detailed],
    queryFn: async ({ signal }): Promise<RaceStatsResponse> => {
      const { data } = await apiClient.post(
        '/ApiStatsService/GetRaceStats',
        { SiteName: site, Period: period, Detailed: detailed },
        { signal },
      );
      const result = Array.isArray(data?.result) ? data.result[0] : data;
      const payload: RaceStatsResponse = typeof result === 'string' ? JSON.parse(result) : result;
      if (!payload || siteKey(payload.site ?? '') !== site || payload.period !== period) {
        throw new Error('The server returned stats for a different site or period.');
      }
      return payload;
    },
    placeholderData: (previous, previousQuery) => {
      const previousKey = previousQuery?.queryKey;
      return previous?.enabled && !previous.error && previousKey?.[1] === site && previousKey[3] === detailed
        ? previous
        : undefined;
    },
    refetchInterval: 30000,
    refetchOnWindowFocus: false,
  });

  const { data, error, isFetching, isPlaceholderData, isPending, isPaused } = raceStats;
  const statsSites = data?.sites ?? [];
  const selectedSite = allSites ? undefined : statsSites.find(({ name }) => siteKey(name) === site);
  const totals = statsSites.reduce<Traffic>((sum, row) => ({
    inBytes: sum.inBytes + row.inBytes,
    outBytes: sum.outBytes + row.outBytes,
    inFiles: sum.inFiles + row.inFiles,
    outFiles: sum.outFiles + row.outFiles,
  }), EMPTY_TRAFFIC);
  const knownSites = new Map([...sitesList, ...statsSites.map(({ name }) => name)].map((name) => [siteKey(name), name]));
  const siteOptions = new Map(knownSites);
  if (!allSites && !siteOptions.has(site)) siteOptions.set(site, site);
  const options = [
    { value: '*', label: 'All sites' },
    ...[...siteOptions].sort((a, b) => a[1].localeCompare(b[1])).map(([value, label]) => ({ value, label })),
  ];
  const peers = selectedSite && detailed ? peerTraffic(selectedSite) : [];

  return (
    <Stack>
      <PageHeader tab="stats" title="Statistics" actions={!allSites && (
          <Button component={Link} to={sitePath('*')} variant="subtle" leftSection={<IconArrowLeft size={16} />}>
            All sites
          </Button>
      )} />

      <Card withBorder radius="md" padding="lg">
        <Group align="flex-end" justify="space-between">
          <Group align="flex-end">
            <Select
              label="Site"
              data={options}
              value={site}
              onChange={(value) => value && value !== site && setSearchParams(statsParams(value, period, true))}
              allowDeselect={false}
              searchable
              nothingFoundMessage="No matching sites"
              w={240}
              maw="100%"
            />
            <div>
              <Text id="stats-period-label" size="sm" fw={500} mb={4}>Period</Text>
              <SegmentedControl
                aria-labelledby="stats-period-label"
                value={period}
                onChange={(value) => setSearchParams(statsParams(site, value as Period, detailed))}
                data={PERIODS.map((option) => ({ ...option }))}
              />
            </div>
            {!allSites && (
              <Switch
                label="Peer details"
                checked={detailed}
                onChange={(event) => setSearchParams(statsParams(site, period, event.currentTarget.checked))}
                mb="xs"
              />
            )}
          </Group>
          <ActionIcon
            variant="default"
            size="lg"
            loading={isFetching}
            onClick={() => void raceStats.refetch()}
            aria-label="Refresh stats"
            title="Refresh stats"
          >
            <IconRefresh size="1.2rem" />
          </ActionIcon>
        </Group>
        <Text size="xs" c="dimmed" mt="sm">
          Periods start at the beginning of the UTC day, month, or year. Results reflect the server’s stats retention and minimum file size.
        </Text>
      </Card>

      {isPlaceholderData && data && (
        <Alert role="status" color="blue" title={isPaused ? 'Waiting for a connection' : `Loading ${periodLabel(period).toLowerCase()} stats`}>
          Showing previous results for the selected site filter ({periodLabel(data.period).toLowerCase()}).
        </Alert>
      )}
      {isPending && (
        <Group role="status" gap="xs">
          {isFetching && <Loader size="sm" />}
          <Text size="sm">{isPaused ? 'Waiting for a connection…' : 'Loading transfer stats…'}</Text>
        </Group>
      )}
      {error && (
        <Alert icon={<IconAlertCircle size={16} />} title={data ? 'Could not refresh stats' : 'Could not load stats'} color="red" role="alert">
          {error.message}{data && ' Showing the last loaded results.'}
        </Alert>
      )}
      {data && (!data.enabled || data.error) && (
        <Alert icon={<IconAlertCircle size={16} />} title={data.enabled ? 'Stats unavailable' : 'Stats disabled'} color="yellow" role="status">
          {data.error || 'Stats are disabled on this server.'}
        </Alert>
      )}

      {data?.enabled && !data.error && (
        <>
          <Group>
            <Title order={3}>{selectedSite?.name ?? 'All sites'}</Title>
            <Badge variant="light">{periodLabel(data.period)}</Badge>
            {selectedSite && (
              <Group gap={4}>
                <Text size="sm" c="dimmed">Ratio (in/out)</Text>
                <Ratio {...selectedSite} />
              </Group>
            )}
          </Group>
          <SimpleGrid cols={{ base: 1, sm: 3 }}>
            {[
              { label: 'Incoming (uploaded to site)', bytes: totals.inBytes, files: totals.inFiles, color: IN_COLOR },
              { label: 'Outgoing (downloaded from site)', bytes: totals.outBytes, files: totals.outFiles, color: OUT_COLOR },
              { label: 'Total traffic (in + out)', bytes: bytesFor(totals), files: totals.inFiles + totals.outFiles },
            ].map(({ label, bytes, files, color }) => (
              <Card key={label} withBorder radius="md" padding="lg">
                <Text size="sm" c="dimmed">{label}</Text>
                <Text fw={700} size="xl" c={color}>{formatBytes(bytes)}</Text>
                <Text size="sm" c="dimmed">{files.toLocaleString()} {files === 1 ? 'file' : 'files'}</Text>
              </Card>
            ))}
          </SimpleGrid>
          {allSites && (
            <Card withBorder radius="md" padding="lg">
              <Title order={4} mb="sm">Traffic by site</Title>
              {statsSites.length > 0 ? (
                <TrafficTable key="sites" rows={statsSites} detail={false} siteLink={sitePath} />
              ) : (
                <Text c="dimmed">No sites are available.</Text>
              )}
            </Card>
          )}
          {statsSites.length > 0 && totals.inFiles + totals.outFiles === 0 && (
            <Text c="dimmed" role="status">No transfers in the displayed period.</Text>
          )}
          {selectedSite && detailed && peers.length > 0 && (
            <Card withBorder radius="md" padding="lg">
              <Title order={4} mb="sm">Peer exchange</Title>
              <TrafficTable
                key={site}
                rows={peers}
                detail
                siteLink={(name) => siteKey(name) !== site && knownSites.has(siteKey(name)) ? sitePath(name) : undefined}
              />
            </Card>
          )}
        </>
      )}
    </Stack>
  );
}
