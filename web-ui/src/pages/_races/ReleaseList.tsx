import { useState, type KeyboardEvent, type ReactNode } from 'react';
import { Button, Card, Group, Select, Stack, Table, Text, Tooltip } from '@mantine/core';
import { IconChevronRight } from '@tabler/icons-react';
import { BreakableName } from '../_shared/BreakableName';
import { SortableTh } from '../_shared/SortableTh';
import { SpeedInfo } from '../_shared/SpeedInfo';
import { useMediaQuery } from '@mantine/hooks';
import { useRowLight } from '../_shared/useRowLight';
import { Motion } from '../../components/motion/Motion';
import { motionName } from '../../components/motion/useFancyMotion';
import type { SortDir, SortState } from '../_shared/sortA11y';
import { GLASS_TOOLTIP_STYLES } from '../../components/tooltip';
import { releaseDuration } from './raceAggregate';
import { formatAgo, formatFull, formatSpan } from './raceFormat';
import { CountCell, SectionBadge, SizeCell, SpeedCell } from './RaceCells';
import type { ReleaseSummary } from './raceTypes';
import '../_shared/RowLight.css';
import './Races.css';
import '../_shared/stickyTable.css';

const STEP = 25;

// The cards have no column heads, so a select offers the same sorting.
const CARD_SORTS: { value: string; label: string; dir: SortDir }[] = [
  { value: 'activity', label: 'Latest activity first', dir: 'desc' },
  { value: 'start', label: 'Latest start first', dir: 'desc' },
  { value: 'size', label: 'Largest first', dir: 'desc' },
  { value: 'speed', label: 'Fastest first', dir: 'desc' },
  { value: 'transfers', label: 'Most transfers first', dir: 'desc' },
  { value: 'duration', label: 'Longest first', dir: 'desc' },
  { value: 'release', label: 'Name (A–Z)', dir: 'asc' },
  { value: 'section', label: 'Section (A–Z)', dir: 'asc' },
];

// Releases of the period as a table (cards on phones). Rows open the release;
// the name is a button, so the list also works with the keyboard. "Load more"
// first reveals loaded rows, then asks the server for the next page. An empty
// list keeps the way to older pages, since filters may only match those.
export function ReleaseList({
  releases, sort, onSort, maxSize, maxTransfers, speedReference, nowMs, onOpen,
  hasNextPage, fetchingNext, onFetchNext, emptyText, emptyAction,
}: {
  releases: ReleaseSummary[];
  sort: SortState; onSort: (key: string, firstDir?: SortDir) => void;
  maxSize: number; maxTransfers: number; speedReference: number; nowMs: number;
  onOpen: (release: string) => void;
  hasNextPage: boolean; fetchingNext: boolean; onFetchNext: () => void;
  emptyText: string;
  /** Extra action in the empty state, e.g. clearing filters. */
  emptyAction?: ReactNode;
}) {
  // The seven columns need about 1250 px of window beside the navigation; below, cards with a sort select.
  const isDesktop = useMediaQuery('(min-width: 78em)', false, { getInitialValueInEffect: false });
  const rowLight = useRowLight();
  const [visible, setVisible] = useState(STEP);
  const shown = releases.slice(0, visible);
  const moreLoaded = releases.length - shown.length;

  const loadMore = () => {
    setVisible((v) => v + STEP);
    if (moreLoaded <= STEP && hasNextPage) onFetchNext();
  };

  const started = (r: ReleaseSummary) => (
    <Tooltip label={`Started ${formatFull(r.EarliestTsUnix)} · last transfer ${formatFull(r.LatestTsUnix)}`} withArrow styles={GLASS_TOOLTIP_STYLES}>
      <span className="ra-time">{formatAgo(r.EarliestTsUnix, nowMs)}</span>
    </Tooltip>
  );
  const duration = (r: ReleaseSummary) => (releaseDuration(r) > 0 ? formatSpan(releaseDuration(r)) : '—');

  if (!releases.length) {
    return (
      <Card className="vision-card" radius="md" p="xl">
        <Stack align="center" gap="sm">
          <Text c="dimmed" ta="center" size="sm">{emptyText}</Text>
          {(emptyAction || hasNextPage) && (
            <Group justify="center" gap="xs">
              {emptyAction}
              {hasNextPage && (
                <Button size="xs" variant="light" loading={fetchingNext} onClick={onFetchNext}>Load older releases</Button>
              )}
            </Group>
          )}
        </Stack>
      </Card>
    );
  }

  return (
    <>
      {isDesktop ? (
        <Card className="vision-card cb-sticky-card" radius="md" p={0}>
          <div className="cb-sticky-wrap">
            <Table className="ra-table" highlightOnHover verticalSpacing="xs" horizontalSpacing="sm" stickyHeader stickyHeaderOffset="var(--app-shell-header-height, 0px)">
              <Table.Thead>
                <Table.Tr>
                  <SortableTh label="Release" columnKey="release" sort={sort} onSort={onSort} firstDir="asc" className="ra-grow" />
                  <SortableTh label="Started" columnKey="start" sort={sort} onSort={onSort} sub={{ label: 'by last activity', columnKey: 'activity' }} />
                  <SortableTh label="Duration" columnKey="duration" sort={sort} onSort={onSort} align="right" />
                  <SortableTh label="Section" columnKey="section" sort={sort} onSort={onSort} firstDir="asc" />
                  <SortableTh label="Transfers" columnKey="transfers" sort={sort} onSort={onSort} />
                  <SortableTh label="Volume" columnKey="size" sort={sort} onSort={onSort} />
                  <SortableTh label="Avg speed" columnKey="speed" sort={sort} onSort={onSort} info={<SpeedInfo />} />
                </Table.Tr>
              </Table.Thead>
              <Table.Tbody>
                {shown.map((r) => (
                  <Table.Tr key={r.Release} className="rl-row" style={{ cursor: 'pointer' }} onClick={() => onOpen(r.Release)} {...rowLight}>
                    <Table.Td className="ra-col-release ra-grow">
                      <button
                        type="button" className="ra-release-btn" data-release={r.Release}
                        onClick={(e) => { e.stopPropagation(); onOpen(r.Release); }}
                        aria-label={`Open ${r.Release}`}
                      >
                        <Motion name={motionName('rel', r.Release)} default="none" share="cb-move">
                          <span><BreakableName name={r.Release} /></span>
                        </Motion>
                      </button>
                    </Table.Td>
                    <Table.Td>{started(r)}</Table.Td>
                    <Table.Td ta="right"><span className="ra-num ra-dim">{duration(r)}</span></Table.Td>
                    <Table.Td><SectionBadge section={r.Section} /></Table.Td>
                    <Table.Td><CountCell count={r.TransferCount} max={maxTransfers} /></Table.Td>
                    <Table.Td><SizeCell bytes={r.TotalSizeBytes} max={maxSize} /></Table.Td>
                    <Table.Td><SpeedCell kbs={r.AvgSpeedKBs} reference={speedReference} /></Table.Td>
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
              aria-label="Sort releases" size="sm" radius="md" w={210} allowDeselect={false}
              data={CARD_SORTS.map(({ value, label }) => ({ value, label }))}
              value={sort.key}
              onChange={(v) => { const pick = CARD_SORTS.find((o) => o.value === v); if (pick) onSort(pick.value, pick.dir); }}
            />
          </Group>
          <div className="ra-cards">
            {shown.map((r) => {
              const onKey = (e: KeyboardEvent<HTMLDivElement>) => {
                if (e.target !== e.currentTarget || (e.key !== 'Enter' && e.key !== ' ')) return;
                e.preventDefault();
                onOpen(r.Release);
              };
              return (
                <Card
                  key={r.Release} className="vision-card ra-card" radius="md" p="sm" withBorder
                  role="button" tabIndex={0} aria-label={`Open ${r.Release}`} data-release={r.Release}
                  onClick={() => onOpen(r.Release)} onKeyDown={onKey}
                >
                  <div className="ra-card-head">
                    <Motion name={motionName('rel', r.Release)} default="none" share="cb-move">
                      <span className="ra-card-name"><BreakableName name={r.Release} /></span>
                    </Motion>
                    <IconChevronRight size={16} aria-hidden="true" style={{ opacity: 0.5, flexShrink: 0 }} />
                  </div>
                  <div className="ra-card-meta">
                    <SectionBadge section={r.Section} />
                    <span className="ra-time" title={formatFull(r.EarliestTsUnix)}>{formatAgo(r.EarliestTsUnix, nowMs)}</span>
                    <span className="ra-num ra-dim">· {duration(r)}</span>
                  </div>
                  <div className="ra-card-stats">
                    <div><span className="ra-card-label">Transfers</span><CountCell count={r.TransferCount} max={maxTransfers} bar={false} /></div>
                    <div><span className="ra-card-label">Volume</span><SizeCell bytes={r.TotalSizeBytes} max={maxSize} bar={false} /></div>
                    <div><span className="ra-card-label">Avg speed</span><SpeedCell kbs={r.AvgSpeedKBs} reference={speedReference} bar={false} /></div>
                  </div>
                </Card>
              );
            })}
          </div>
        </Stack>
      )}
      {(moreLoaded > 0 || hasNextPage) && (
        <Group justify="center">
          <Button variant="light" className="load-more-glow-btn" loading={fetchingNext} onClick={loadMore}>
            {moreLoaded > 0 ? `Show ${Math.min(STEP, moreLoaded)} more` : 'Load older releases'}
          </Button>
        </Group>
      )}
    </>
  );
}
