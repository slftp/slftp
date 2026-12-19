import { useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { Badge, Button, Group, Stack, Text, Tooltip } from '@mantine/core';
import { useDebouncedValue } from '@mantine/hooks';
import { IconDatabase, IconFilterOff, IconInfoCircle } from '@tabler/icons-react';
import { useNavigate, useParams } from 'react-router-dom';
import { PageHeader } from '../components/PageHeader';
import { QueryError } from './_shared/QueryError';
import { BreakableName } from './_shared/BreakableName';
import { Motion } from '../components/motion/Motion';
import { motionName } from '../components/motion/useFancyMotion';
import { StatsSkeleton } from './_shared/StatsSkeleton';
import type { SortDir, SortState } from './_shared/sortA11y';
import { GLASS_TOOLTIP_STYLES, INFO_TOOLTIP_EVENTS } from '../components/tooltip';
import { ActivityPanel } from './_races/ActivityPanel';
import { filterReleases, periodKpis, sortReleases } from './_races/raceAggregate';
import { ReleaseControls } from './_races/RaceControls';
import { RaceKpis } from './_races/RaceKpis';
import { median } from './_races/raceSpeed';
import { NO_LIST_FILTERS, PERIODS, splitSections, type ListFilters, type RacePeriod } from './_races/raceTypes';
import { ReleaseList } from './_races/ReleaseList';
import { ReleaseView } from './_races/ReleaseView';
import { usePrefetchRelease, useKnownSections, useRecentLines, useReleaseList, useReleaseTransfers } from './_races/useRaceData';
import { RefreshControls } from './_shared/RefreshControls';
import '../components/palette.css';

// The race history. The list shows the releases of a period (search and
// sections run on the server, so they reach the whole database); a release
// opens at /races/NAME, which survives reloads and can be shared as a link.

function useNow(intervalMs: number): number {
  const [now, setNow] = useState(() => Date.now());
  useEffect(() => {
    const id = window.setInterval(() => setNow(Date.now()), intervalMs);
    return () => window.clearInterval(id);
  }, [intervalMs]);
  return now;
}

const uniqueSorted = (values: string[]) => Array.from(new Set(values.map((v) => v.trim()).filter(Boolean))).sort((a, b) => a.localeCompare(b));

export function Races() {
  const release = useParams().releaseName ?? '';
  const navigate = useNavigate();
  const isReleaseView = release !== '';
  const setRelease = (name: string) => navigate(name ? `/races/${encodeURIComponent(name)}` : '/races');

  const [autoRefresh, setAutoRefresh] = useState(true);
  const prefetchRelease = usePrefetchRelease();

  // A release opens at the top of the page; "All releases" returns to where
  // the list was left. Runs in the commit, so a page transition captures the
  // old view where it was and the new one where it will be. 'instant' beats
  // the page's smooth scrolling, which would still be gliding at that point
  // (and would move with reduced motion, too).
  const listScroll = useRef(0);
  // Only the latest click opens, and none once the page has been left.
  const openRequest = useRef(0);
  useEffect(() => () => { openRequest.current += 1; }, []);
  const openRelease = (name: string) => {
    const request = ++openRequest.current;
    void prefetchRelease(name).then(() => {
      if (request !== openRequest.current) return;
      listScroll.current = window.scrollY;
      setRelease(name);
    });
  };
  // Keyboard focus follows the view: the release title after opening, the
  // row that was opened after going back. Not on the first render, so a link
  // or reload does not pull focus away from where the browser put it.
  const lastOpened = useRef(release);
  const firstRender = useRef(true);
  useLayoutEffect(() => {
    window.scrollTo({ top: release ? 0 : listScroll.current, behavior: 'instant' });
    if (firstRender.current) { firstRender.current = false; return; }
    if (release) {
      lastOpened.current = release;
      document.querySelector<HTMLElement>('.ra-subtitle-release')?.focus({ preventScroll: true });
    } else if (lastOpened.current) {
      document.querySelector<HTMLElement>(`[data-release="${CSS.escape(lastOpened.current)}"]`)?.focus({ preventScroll: true });
    }
  }, [release]);
  const [period, setPeriod] = useState<RacePeriod>('24h');
  const [search, setSearch] = useState('');
  const [debouncedSearch] = useDebouncedValue(search.trim(), 350);
  const [filters, setFilters] = useState<ListFilters>(NO_LIST_FILTERS);
  // Latest activity first is the server's paging order: older pages only add
  // rows below, and the most recently active release stays on top.
  const [sort, setSort] = useState<SortState>({ key: 'activity', dir: 'desc' });
  const onSort = (key: string, firstDir: SortDir = 'desc') =>
    setSort((p) => (p.key === key ? { key, dir: p.dir === 'asc' ? 'desc' : 'asc' } : { key, dir: firstDir }));
  const nowMs = useNow(30000);

  const list = useReleaseList({ period, search: debouncedSearch, sections: filters.sections, enabled: !isReleaseView, autoRefresh });
  const recent = useRecentLines({ enabled: !isReleaseView, autoRefresh });
  const knownSections = useKnownSections();

  const sectionSet = useMemo(() => new Set(filters.sections), [filters.sections]);
  const recentLines = useMemo(() => {
    const lines = recent.data ?? [];
    return sectionSet.size ? lines.filter((l) => sectionSet.has((l.Section || '').trim())) : lines;
  }, [recent.data, sectionSet]);
  const sectionOptions = useMemo(() => uniqueSorted([
    ...(knownSections.data ?? []),
    ...(recent.data ?? []).map((l) => l.Section || ''),
    ...list.releases.flatMap((r) => splitSections(r.Section)),
    ...filters.sections,
  ]), [knownSections.data, recent.data, list.releases, filters.sections]);

  const speedReference = useMemo(() => median(list.releases.map((r) => r.AvgSpeedKBs)), [list.releases]);
  const filtered = useMemo(() => filterReleases(list.releases, filters, speedReference), [list.releases, filters, speedReference]);
  const sorted = useMemo(() => sortReleases(filtered, sort), [filtered, sort]);
  const kpis = useMemo(() => periodKpis(filtered), [filtered]);
  const maxSize = Math.max(0, ...filtered.map((r) => r.TotalSizeBytes));
  const maxTransfers = Math.max(0, ...filtered.map((r) => r.TransferCount));

  const periodLabel = PERIODS.find((p) => p.value === period)?.label ?? '';
  const scope = period === 'all' ? 'all time' : `last ${periodLabel}`;
  const scopeText = period === 'all' ? 'the whole database' : `the ${scope}`;
  const more = Boolean(list.hasNextPage);
  // Size, transfer and speed filters run in the browser and only see the loaded pages.
  const extraFilters = filters.minSizeBytes > 0 || filters.minTransfers > 0 || filters.speed !== 'all';
  const partialHint = more && (sort.key !== 'activity' || sort.dir !== 'desc' || extraFilters);
  const loaded = list.releases.length;
  const inSections = filters.sections.length ? ` in the selected ${filters.sections.length === 1 ? 'section' : 'sections'}` : '';
  const filteredOut = extraFilters && loaded > 0;
  const emptyText = filteredOut
    ? (more
      ? `None of the ${loaded.toLocaleString()} releases loaded so far match the size, transfer and speed filters. Older releases may.`
      : `None of the ${loaded.toLocaleString()} releases in ${scopeText} match the size, transfer and speed filters.`)
    : debouncedSearch
      ? `No release matching "${debouncedSearch}"${inSections} in ${scopeText}.`
      : `No races recorded${inSections} in ${scopeText}.`;
  const clearExtraFilters = () => setFilters((p) => ({ ...NO_LIST_FILTERS, sections: p.sections }));

  // The release view's transfers (same cache as ReleaseView) for the header's freshness controls.
  const transfers = useReleaseTransfers({ release, autoRefresh });
  const refresh = () => {
    if (isReleaseView) { void transfers.refetch(); return; }
    void list.refetch();
    void recent.refetch();
  };

  return (
    <Stack gap="md">
      <PageHeader
        tab="races"
        title="Races"
        titleAddon={(
          <Tooltip label="Read from slFtp's own race history database. Speeds are recorded for transfers made since this version." multiline w={280} withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
            <Badge variant="light" color="grape" size="sm" leftSection={<IconDatabase size={11} />} rightSection={<IconInfoCircle size={11} style={{ opacity: 0.7 }} />} style={{ cursor: 'help' }}>slftp race DB</Badge>
          </Tooltip>
        )}
        subtitle={isReleaseView
          ? (
            // The release name travels from its row up into the title (Vision).
            <Motion name={motionName('rel', release)} default="none" share="cb-move">
              <Text component="span" fw="var(--fw-bold)" className="ra-subtitle-release" tabIndex={-1}><BreakableName name={release} /></Text>
            </Motion>
          )
          : 'Releases, routes and speeds of past races'}
        actions={(
          <Group gap="sm" wrap="wrap">
            <RefreshControls
              updatedAt={isReleaseView ? transfers.dataUpdatedAt : list.dataUpdatedAt}
              refreshing={isReleaseView ? transfers.isFetching : list.isFetching || recent.isFetching}
              onRefresh={refresh}
              auto={{ on: autoRefresh, onChange: setAutoRefresh, hint: 'Reads the race history again every 30 s.' }}
            />
          </Group>
        )}
      />

      {isReleaseView ? (
        <ReleaseView key={release} release={release} onBack={() => setRelease('')} autoRefresh={autoRefresh} />
      ) : (
        <>
          <ReleaseControls
            search={search} onSearch={setSearch}
            period={period} onPeriod={setPeriod}
            filters={filters} onFilters={(next) => setFilters((p) => ({ ...p, ...next }))}
            sectionOptions={sectionOptions}
          />

          {list.error ? (
            <QueryError title="Releases could not be loaded" error={list.error} onRetry={() => void list.refetch()} retrying={list.isFetching} />
          ) : list.isLoading ? (
            <StatsSkeleton />
          ) : (
            <div className="sd-content" data-busy={list.isPlaceholderData || undefined}>
              <Stack gap="md">
                <RaceKpis kpis={kpis} more={more} scope={scope} />
                <ActivityPanel lines={recentLines} nowMs={nowMs} error={recent.error ?? undefined} />
                {partialHint && (
                  <Text size="xs" c="dimmed">Sorting and the extra filters cover the {list.releases.length.toLocaleString()} releases loaded so far; load older releases to include them.</Text>
                )}
                <ReleaseList
                  key={`${period}|${debouncedSearch}|${filters.sections.join(',')}`}
                  releases={sorted}
                  sort={sort} onSort={onSort}
                  maxSize={maxSize} maxTransfers={maxTransfers} speedReference={speedReference}
                  nowMs={nowMs}
                  onOpen={openRelease}
                  hasNextPage={more} fetchingNext={list.isFetchingNextPage} onFetchNext={() => list.fetchNextPage()}
                  emptyText={emptyText}
                  emptyAction={filteredOut && <Button size="xs" variant="default" leftSection={<IconFilterOff size={14} />} onClick={clearExtraFilters}>Clear these filters</Button>}
                />
              </Stack>
            </div>
          )}
        </>
      )}
    </Stack>
  );
}
