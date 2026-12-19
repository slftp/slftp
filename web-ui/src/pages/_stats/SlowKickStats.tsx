import { ActionIcon, Alert, Box, Button, Card, Group, Select, Stack, Table, Text, Title, Tooltip, UnstyledButton } from '@mantine/core';
import { useMediaQuery } from '@mantine/hooks';
import { IconArrowLeft, IconArrowNarrowRight, IconInfoCircle, IconSortAscending, IconSortDescending } from '@tabler/icons-react';
import { useRef, useState } from 'react';
import { useTheme } from '../../context/ThemeContext';
import { Bar } from '../_shared/Bars';
import { formatDateTime, formatWhenMs } from '../_shared/format';
import { PALETTE } from '../../components/palette';
import { QueryError } from '../_shared/QueryError';
import { SITE_PALETTE } from '../_shared/siteColors';
import { SortableTh } from '../_shared/SortableTh';
import { StatsSkeleton } from '../_shared/StatsSkeleton';
import { GLASS_TOOLTIP_STYLES, INFO_TOOLTIP_EVENTS } from '../../components/tooltip';
import { useRowLight } from '../_shared/useRowLight';
import { useSiteColorMap } from '../_shared/useSiteColors';
import { OutcomeBar } from './OutcomeBar';
import { SiteChip } from './SiteChip';
import { SlowKickCards } from './SlowKickCards';
import { SlowKickKpis } from './SlowKickKpis';
import { KICK_RATE_HINT, formatPercent, kickRate, kickRateColor, kicksByTarget, plural, routesOf, sortRoutes, sumRoutes } from './slowKickData';
import type { SortDir, SortState } from './statsTypes';
import type { useSlowKickStats } from './useStatsData';
import '../_shared/RowLight.css';
import '../_shared/statsShared.css';
import '../_shared/stickyTable.css';

const SORT_OPTIONS: { value: string; label: string; firstDir: SortDir }[] = [
  { value: 'rate', label: 'Kick rate', firstDir: 'desc' },
  { value: 'count', label: 'Slow kicks', firstDir: 'desc' },
  { value: 'attempts', label: 'Attempts', firstDir: 'desc' },
  { value: 'successful', label: 'Successful', firstDir: 'desc' },
  { value: 'other', label: 'Other failures', firstDir: 'desc' },
  { value: 'lastKick', label: 'Last kick', firstDir: 'desc' },
  { value: 'source', label: 'Source site', firstDir: 'asc' },
  { value: 'target', label: 'Target site', firstDir: 'asc' },
];

// An outcome count: in its colour once it happened, dimmed at zero, a dash
// when the route has no recorded attempts.
function Count({ value, color }: { value: number | null; color: string }) {
  return <Text size="sm" fw={600} ff="monospace" style={{ color: value ? color : 'var(--mantine-color-dimmed)' }}>{value === null ? '—' : value.toLocaleString()}</Text>;
}

export function SlowKickStats({ query, target, onTarget }: {
  query: ReturnType<typeof useSlowKickStats>;
  /** The open target site, '*' for all. */
  target: string;
  onTarget: (target: string) => void;
}) {
  const [source, setSource] = useState('*');
  const [sort, setSort] = useState<SortState>({ key: 'rate', dir: 'desc' });
  // The eight columns grow with the UI size; where they do not fit, cards take over.
  const { currentDensity } = useTheme();
  const isDesktop = useMediaQuery(currentDensity === 'lg' ? '(min-width: 96em)' : '(min-width: 84em)', false, { getInitialValueInEffect: false });
  const rowLight = useRowLight();
  // Opening a target moves the focus to the heading, going back to its first row.
  const pendingFocus = useRef<{ view: 'overview' | 'target'; name: string } | null>(null);
  const { data, error, isFetching, isPlaceholderData, refetch } = query;
  const routes = routesOf(data);
  const colorMap = useSiteColorMap(routes.flatMap((row) => [row.sourceSite, row.targetSite]));
  const colorOf = (name: string) => colorMap.get(name.trim()) ?? SITE_PALETTE[0];

  if (error || data?.error) {
    return <QueryError title="Slow-kick stats could not be loaded" error={error ?? data?.error}
      onRetry={() => void refetch()} retrying={isFetching} />;
  }
  if (!data) return <StatsSkeleton />;
  if (!data.enabled) {
    return <Alert className="alert-glass-warn" color="yellow" title="Stats disabled">
      Route statistics require the slftp stats database.
    </Alert>;
  }

  const allTargets = target === '*';
  const sources = [...new Set(routes.map((row) => row.sourceSite))];
  if (source !== '*' && !sources.includes(source)) sources.push(source);
  sources.sort((a, b) => a.localeCompare(b));
  const rows = sortRoutes(routes.filter((row) => source === '*' || row.sourceSite === source), sort);
  const sum = sumRoutes(rows);
  const sumRate = kickRate(sum);
  const maxKicks = rows.reduce((max, row) => Math.max(max, row.count), 0);
  const targetKicks = kicksByTarget(routes);

  const onSort = (key: string, firstDir: SortDir = 'desc') =>
    setSort((p) => (p.key === key ? { key, dir: p.dir === 'asc' ? 'desc' : 'asc' } : { key, dir: firstDir }));
  const openTarget = (name: string) => {
    pendingFocus.current = { view: 'target', name };
    setSource('*');
    onTarget(name);
  };
  const showAllTargets = () => {
    pendingFocus.current = { view: 'overview', name: target };
    onTarget('*');
  };
  const focusPending = (view: 'overview' | 'target', name: string, node: HTMLElement | null) => {
    if (!node || pendingFocus.current?.view !== view || pendingFocus.current.name !== name) return;
    pendingFocus.current = null;
    node.focus();
  };

  return (
    <Stack gap="md" className="sd-content" data-busy={isPlaceholderData} aria-busy={isPlaceholderData}>
      <SlowKickKpis rows={rows} allRoutes={allTargets && source === '*'} colorOf={colorOf} />

      <Card withBorder radius="md" p={0} className="vision-card no-lift cb-sticky-card">
        <Group justify="space-between" align="center" p="md" pb="xs" wrap="wrap" gap="sm">
          <Group gap="sm" align="center">
            {!allTargets && (
              <>
                <Button variant="subtle" color="gray" size="xs" leftSection={<IconArrowLeft size={14} />} onClick={showAllTargets}>All targets</Button>
                <SiteChip name={target} color={colorOf(target)} />
              </>
            )}
            <Group gap={6} align="center" wrap="nowrap">
              <Title order={4} tabIndex={-1} ref={(node) => focusPending('target', target, node)}>{allTargets ? 'FXP Routes' : 'Incoming FXP Routes'}</Title>
              <Tooltip label={KICK_RATE_HINT} multiline w={300} withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
                <IconInfoCircle size={13} style={{ opacity: 0.55, cursor: 'help', flexShrink: 0 }} aria-label="About the kick rate" />
              </Tooltip>
            </Group>
          </Group>
          <Group gap={6} wrap="wrap">
            <Select
              aria-label="Source site" size="xs" w={170} searchable allowDeselect={false}
              value={source} onChange={(value) => setSource(value ?? '*')}
              data={[{ value: '*', label: 'All sources' }, ...sources.map((name) => ({ value: name, label: name }))]}
            />
            {!isDesktop && (
              <Group gap={6} wrap="nowrap">
                <Select
                  aria-label="Sort routes by" size="xs" w={140} allowDeselect={false}
                  data={SORT_OPTIONS.map(({ value, label }) => ({ value, label }))}
                  value={sort.key}
                  onChange={(value) => {
                    const option = SORT_OPTIONS.find((o) => o.value === value);
                    if (option) setSort({ key: option.value, dir: option.firstDir });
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
        </Group>

        {rows.length === 0 ? (
          <Text size="sm" c="dimmed" ta="center" py="lg">No matching FXP routes in this period. Try a longer one.</Text>
        ) : !isDesktop ? (
          <SlowKickCards
            rows={rows} colorOf={colorOf} onOpen={allTargets ? openTarget : undefined}
            focusRef={(name, node) => focusPending('overview', name, node)}
          />
        ) : (
          <Box className="cb-sticky-wrap">
            <Table className="sd-table" aria-label="FXP route outcomes" highlightOnHover verticalSpacing="xs" horizontalSpacing="sm" stickyHeader stickyHeaderOffset="var(--app-shell-header-height, 0px)" styles={{ th: { borderBottom: '1px solid var(--glass-border)' } }}>
              <Table.Thead>
                <Table.Tr>
                  <SortableTh label="Source" columnKey="source" sort={sort} onSort={onSort} firstDir="asc" />
                  <SortableTh label="Target" columnKey="target" sort={sort} onSort={onSort} firstDir="asc" />
                  <SortableTh label="Attempts" columnKey="attempts" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Successful" columnKey="successful" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Slow kicks" columnKey="count" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Failed" sortLabel="Other failures" columnKey="other" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Kick rate" columnKey="rate" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Last kick" columnKey="lastKick" sort={sort} onSort={onSort} align="right" />
                </Table.Tr>
              </Table.Thead>
              <Table.Tbody>
                {rows.map((row) => {
                  const rate = kickRate(row);
                  const lastKick = row.lastKickUnix === null ? null : row.lastKickUnix * 1000;
                  return (
                    <Table.Tr
                      key={JSON.stringify([row.sourceSite, row.targetSite])} className="rl-row sd-row"
                      style={allTargets ? { cursor: 'pointer' } : undefined}
                      onClick={allTargets ? () => openTarget(row.targetSite) : undefined}
                      {...rowLight}
                    >
                      <Table.Td>
                        <SiteChip name={row.sourceSite} color={colorOf(row.sourceSite)} />
                      </Table.Td>
                      <Table.Td>
                        {allTargets ? (
                          <>
                            <UnstyledButton
                              type="button" className="sd-site-btn"
                              aria-label={`Show all routes to ${row.targetSite}`}
                              ref={(node) => focusPending('overview', row.targetSite, node)}
                              onClick={(event) => {
                                event.stopPropagation();
                                openTarget(row.targetSite);
                              }}
                            >
                              <SiteChip name={row.targetSite} color={colorOf(row.targetSite)} />
                              <span className="sd-cue">All routes <IconArrowNarrowRight size={14} aria-hidden="true" /></span>
                            </UnstyledButton>
                            <div className="sd-cell-sub" style={{ paddingLeft: '0.25rem' }}>{plural(targetKicks.get(row.targetSite) ?? 0, 'total kick')}</div>
                          </>
                        ) : <SiteChip name={row.targetSite} color={colorOf(row.targetSite)} />}
                      </Table.Td>
                      <Table.Td>
                        <div className="sd-cell" style={{ gap: 5 }}>
                          <Text size="sm" fw="var(--fw-bold)" ff="monospace" c={row.attempts ? undefined : 'dimmed'}>{row.attempts ? row.attempts.toLocaleString() : '—'}</Text>
                          {row.attempts > 0 && <OutcomeBar row={row} width={90} />}
                        </div>
                      </Table.Td>
                      <Table.Td><div className="sd-cell"><Count value={row.attempts ? row.successful : null} color={PALETTE.okText} /></div></Table.Td>
                      <Table.Td>
                        <div className="sd-cell">
                          <div className="sd-cell-top">
                            <Count value={row.count} color={PALETTE.badText} />
                            <span className="sd-hide-md"><Bar value={row.count} max={row.count > 0 ? maxKicks : 0} color={PALETTE.bad} /></span>
                          </div>
                          {row.legacyCount > 0 && <span className="sd-cell-sub">{row.legacyCount.toLocaleString()} earlier</span>}
                        </div>
                      </Table.Td>
                      <Table.Td><div className="sd-cell"><Count value={row.attempts ? row.otherFailures : null} color={PALETTE.warnText} /></div></Table.Td>
                      <Table.Td style={{ textAlign: 'right' }}>
                        <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: kickRateColor(rate) }}>{rate === null ? '—' : formatPercent(rate)}</Text>
                      </Table.Td>
                      <Table.Td style={{ textAlign: 'right' }}>
                        <Text size="sm" c="dimmed" ff="monospace" title={lastKick === null ? 'No slow kick in this period' : formatDateTime(lastKick, true)}>{lastKick === null ? '—' : formatWhenMs(lastKick)}</Text>
                      </Table.Td>
                    </Table.Tr>
                  );
                })}
              </Table.Tbody>
              <Table.Tfoot>
                <Table.Tr className="rl-total-row">
                  <Table.Td colSpan={2}>
                    <Group gap={8} wrap="nowrap">
                      <Box style={{ width: 3, height: 18, borderRadius: 2, background: 'var(--primary-light)' }} />
                      <Text size="sm" fw="var(--fw-heavy)" tt="uppercase" style={{ letterSpacing: '0.1em' }}>Total</Text>
                      <Text size="xs" c="dimmed">{plural(rows.length, 'route')}</Text>
                    </Group>
                  </Table.Td>
                  <Table.Td><div className="sd-cell"><Text size="sm" fw="var(--fw-heavy)" ff="monospace">{sum.attempts.toLocaleString()}</Text></div></Table.Td>
                  <Table.Td><div className="sd-cell"><Count value={sum.successful} color={PALETTE.okText} /></div></Table.Td>
                  <Table.Td>
                    <div className="sd-cell">
                      <Count value={sum.count} color={PALETTE.badText} />
                      {sum.legacyCount > 0 && <span className="sd-cell-sub">{sum.legacyCount.toLocaleString()} earlier</span>}
                    </div>
                  </Table.Td>
                  <Table.Td><div className="sd-cell"><Count value={sum.otherFailures} color={PALETTE.warnText} /></div></Table.Td>
                  <Table.Td style={{ textAlign: 'right' }}>
                    <Text size="sm" fw="var(--fw-heavy)" ff="monospace" style={{ color: kickRateColor(sumRate) }}>{sumRate === null ? '—' : formatPercent(sumRate)}</Text>
                  </Table.Td>
                  <Table.Td />
                </Table.Tr>
              </Table.Tfoot>
            </Table>
          </Box>
        )}
      </Card>
    </Stack>
  );
}
