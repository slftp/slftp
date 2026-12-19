import { Alert, Badge, Button, Paper, Stack, Tabs, Text, Tooltip } from '@mantine/core';
import { IconAlertCircle, IconArrowDownLeft, IconArrowLeft, IconArrowUpRight, IconDatabase, IconInfoCircle } from '@tabler/icons-react';
import { useQueryClient } from '@tanstack/react-query';
import { useEffect, useRef, useState } from 'react';
import { useSearchParams } from 'react-router-dom';
import { GLASS_TOOLTIP_STYLES, INFO_TOOLTIP_EVENTS } from '../components/tooltip';
import { PageHeader } from '../components/PageHeader';
import { QueryError } from './_shared/QueryError';
import { RefreshControls } from './_shared/RefreshControls';
import { StatsSkeleton } from './_shared/StatsSkeleton';
import { FlowPanel } from './_stats/FlowPanel';
import { PeerExchangePanel } from './_stats/PeerExchangePanel';
import { SiteDetailHeader } from './_stats/SiteDetailHeader';
import { SitesOverview } from './_stats/SitesOverview';
import { SlowKickStats } from './_stats/SlowKickStats';
import { StatsControls } from './_stats/StatsControls';
import { StatsKpis } from './_stats/StatsKpis';
import { IN_COLOR, OUT_COLOR } from './_stats/statsTypes';
import type { Period, SortDir, SortState } from './_stats/statsTypes';
import { useSlowKickStats, useStatsData } from './_stats/useStatsData';
import { hasLinkSite, statsPeriodOf, statsSiteOf, withStatsState } from './_stats/statsUrl';
import './_shared/statsShared.css';
import './_stats/StatsDb.css';
import '../components/palette.css';

export function Stats() {
  const queryClient = useQueryClient();
  const [view, setView] = useState('transfers');
  const showSlowKicks = view === 'slow-kicks';
  const pendingFocus = useRef<{ view: 'overview' | 'details'; name: string } | null>(null);
  // Site and period live in the URL (see _stats/statsUrl.ts): opening a site
  // is a history entry, a period change replaces the current one.
  const [searchParams, setSearchParams] = useSearchParams();
  const site = statsSiteOf(searchParams);
  const period = statsPeriodOf(searchParams);
  const setSite = (name: string) => setSearchParams((prev) => withStatsState(prev, { site: name }));
  const setPeriod = (next: Period) => setSearchParams((prev) => withStatsState(prev, { period: next }), { replace: true });
  // A ?site= link (e.g. from Stats Live) already opens the site on the first
  // render; here it only becomes the page's own parameter.
  const linked = hasLinkSite(searchParams);
  useEffect(() => {
    if (linked) setSearchParams((prev) => withStatsState(prev, { site: statsSiteOf(prev) }), { replace: true });
  }, [linked, setSearchParams]);

  const [mainSort, setMainSort] = useState<SortState>({ key: 'total', dir: 'desc' });
  const [inSort, setInSort] = useState<SortState>({ key: 'bytes', dir: 'desc' });
  const [outSort, setOutSort] = useState<SortState>({ key: 'bytes', dir: 'desc' });
  const makeSortHandler = (set: (fn: (p: SortState) => SortState) => void) => (key: string, firstDir: SortDir = 'desc') =>
    set((p) => (p.key === key ? { key, dir: p.dir === 'asc' ? 'desc' : 'asc' } : { key, dir: firstDir }));
  const onMainSort = makeSortHandler(setMainSort);
  const onInSort = makeSortHandler(setInSort);
  const onOutSort = makeSortHandler(setOutSort);

  const {
    query: { isLoading, error, isFetching, isPlaceholderData, dataUpdatedAt, refetch },
    data, siteOptions, statsSites, totals, selectedSite, colorOf, inSpeedMedian, outSpeedMedian,
  } = useStatsData(site, period);
  const slowKicks = useSlowKickStats(site, period, showSlowKicks);

  const openSiteDetails = (name: string) => {
    pendingFocus.current = { view: 'details', name };
    setSite(name);
  };

  const returnToOverview = () => {
    pendingFocus.current = { view: 'overview', name: site };
    setSite('*');
  };

  const focusPendingNode = (view: 'overview' | 'details', name: string, node: HTMLElement | null) => {
    if (!node || pendingFocus.current?.view !== view || pendingFocus.current.name !== name) return;
    pendingFocus.current = null;
    node.focus();
  };

  const disabled = !!data && !data.enabled;

  const content = (() => {
    if (error && !data) {
      return <QueryError title="Stats DB could not be loaded" error={error} onRetry={() => void refetch()} retrying={isFetching} />;
    }
    if (disabled) {
      return (
        <Alert className="alert-glass-warn" icon={<IconAlertCircle size="1rem" />} title="Stats Disabled" color="yellow">
          {data?.error || 'Stats are disabled.'}
        </Alert>
      );
    }
    if (isLoading || !data) return <StatsSkeleton />;

    return (
      <Stack gap="md" className="sd-content" data-busy={isPlaceholderData} aria-busy={isPlaceholderData}>
        <StatsKpis totals={totals} sites={statsSites} allSites={site === '*'} colorOf={colorOf} />

        {site === '*' && (
          <SitesOverview
            sites={statsSites}
            totals={totals}
            sort={mainSort}
            onSort={onMainSort}
            colorOf={colorOf}
            inSpeedMedian={inSpeedMedian}
            outSpeedMedian={outSpeedMedian}
            onOpen={openSiteDetails}
            focusRef={(name, node) => focusPendingNode('overview', name, node)}
          />
        )}

        {site !== '*' && !selectedSite && (
          <Paper className="vision-card" p="xl" radius="md">
            <Stack align="center" gap="xs">
              <Text fw="var(--fw-bold)">No transfers for {site} in this period</Text>
              <Text size="sm" c="dimmed">Try a longer period, or pick another site.</Text>
              <Button variant="default" size="xs" leftSection={<IconArrowLeft size={14} />} onClick={returnToOverview}>All sites</Button>
            </Stack>
          </Paper>
        )}

        {selectedSite && (
          <>
            <SiteDetailHeader
              site={selectedSite}
              color={colorOf(selectedSite.name)}
              onBack={returnToOverview}
              titleRef={(node) => focusPendingNode('details', selectedSite.name, node)}
            />
            <PeerExchangePanel
              self={selectedSite.name}
              inEntries={selectedSite.inBySite ?? []}
              outEntries={selectedSite.outBySite ?? []}
              colorOf={colorOf}
            />
            <FlowPanel
              title="Incoming" hint={`other → ${selectedSite.name} (uploaded to this site)`}
              icon={IconArrowDownLeft} color={IN_COLOR} self={selectedSite.name}
              entries={selectedSite.inBySite ?? []} totalBytes={selectedSite.inBytes}
              reversed colorOf={colorOf} sort={inSort} onSort={onInSort}
            />
            <FlowPanel
              title="Outgoing" hint={`${selectedSite.name} → other (downloaded from this site)`}
              icon={IconArrowUpRight} color={OUT_COLOR} self={selectedSite.name}
              entries={selectedSite.outBySite ?? []} totalBytes={selectedSite.outBytes}
              reversed={false} colorOf={colorOf} sort={outSort} onSort={onOutSort}
            />
          </>
        )}
      </Stack>
    );
  })();

  return (
    <Stack>
      <PageHeader
        tab="stats"
        title="Statistics"
        subtitle={`${site === '*' ? 'All sites' : site} · ${period}`}
        titleAddon={(
          <Tooltip label="Computed from slFtp's own race history database. Speeds are recorded for transfers made since this version." multiline w={280} position="top-end" withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
            <Badge variant="light" color="grape" size="sm" leftSection={<IconDatabase size={11} />} rightSection={<IconInfoCircle size={11} style={{ opacity: 0.7 }} />} style={{ cursor: 'help' }}>slftp race DB</Badge>
          </Tooltip>
        )}
        actions={(
          <RefreshControls
            updatedAt={showSlowKicks ? slowKicks.dataUpdatedAt : dataUpdatedAt}
            refreshing={showSlowKicks ? slowKicks.isFetching : isFetching} label="Refresh stats"
            hint="Refresh now. The figures also refresh themselves every 30 s."
            onRefresh={() => queryClient.invalidateQueries({ queryKey: [showSlowKicks ? 'slow-kick-stats' : 'race-stats'] })}
          />
        )}
      />

      <StatsControls
        site={site}
        siteOptions={siteOptions}
        onSite={(next) => {
          pendingFocus.current = null;
          setSite(next);
        }}
        period={period}
        onPeriod={setPeriod}
        error={showSlowKicks ? undefined : data?.error}
        slowKicks={showSlowKicks}
      />

      <Tabs value={view} onChange={(next) => setView(next ?? 'transfers')} keepMounted={false}>
        <Tabs.List aria-label="Statistics views">
          <Tabs.Tab value="transfers">Transfers</Tabs.Tab>
          <Tabs.Tab value="slow-kicks">Slow kicks</Tabs.Tab>
        </Tabs.List>
        <Tabs.Panel value="transfers" pt="md">{content}</Tabs.Panel>
        <Tabs.Panel value="slow-kicks" pt="md"><SlowKickStats query={slowKicks} target={site} onTarget={setSite} /></Tabs.Panel>
      </Tabs>
    </Stack>
  );
}
