import { SimpleGrid } from '@mantine/core';
import { IconCircleCheck, IconGauge, IconPlugConnectedX, IconRoute, IconTargetArrow } from '@tabler/icons-react';
import { PALETTE } from '../../components/palette';
import { StatTile } from '../_shared/StatTile';
import { OutcomeBar } from './OutcomeBar';
import { formatPercent, kickRate, kickRateColor, kicksByTarget, plural, sumRoutes } from './slowKickData';
import type { SlowKickRoute } from './statsTypes';

const DIMMED = 'var(--mantine-color-dimmed)';

// The figures of the routes in view. With one target or source picked, the most
// affected target says nothing new, so the success share takes its place.
export function SlowKickKpis({ rows, allRoutes, colorOf }: {
  rows: SlowKickRoute[];
  allRoutes: boolean;
  colorOf: (name: string) => string;
}) {
  const sum = sumRoutes(rows);
  const rate = kickRate(sum);
  const kickedRoutes = rows.filter((row) => row.count > 0);
  const top = kickedRoutes.reduce<SlowKickRoute | null>((best, row) => (!best || row.count > best.count ? row : best), null);
  const topRate = top && kickRate(top);
  const target = [...kicksByTarget(kickedRoutes)].reduce<[string, number] | null>((best, entry) => (!best || entry[1] > best[1] ? entry : best), null);

  return (
    <SimpleGrid cols={{ base: 2, md: 4 }} spacing="sm">
      <StatTile
        label="Slow kicks" value={sum.count.toLocaleString()} icon={IconPlugConnectedX} color={PALETTE.bad}
        sub={`on ${kickedRoutes.length} of ${plural(rows.length, 'route')}${sum.legacyCount > 0 ? ` · ${sum.legacyCount.toLocaleString()} earlier` : ''}`}
      />
      <StatTile
        label="Kick rate" value={rate === null ? '—' : formatPercent(rate)} valueColor={kickRateColor(rate)} icon={IconGauge} color={PALETTE.warn}
        sub={rate === null ? 'no recorded attempts in this period' : (
          <>
            <OutcomeBar row={sum} />
            <div style={{ marginTop: 4 }}>{(sum.count - sum.legacyCount).toLocaleString()} of {plural(sum.attempts, 'attempt')}</div>
          </>
        )}
      />
      <StatTile
        label="Most kicked route" value={top ? `${top.sourceSite} → ${top.targetSite}` : '—'} valueColor={top ? undefined : DIMMED} mono={!!top}
        sub={top ? `${plural(top.count, 'slow kick')}${topRate === null ? '' : ` · ${formatPercent(topRate)} rate`}` : 'no slow kicks in this period'}
        icon={IconRoute} color="var(--primary-light)"
      />
      {allRoutes ? (
        <StatTile
          label="Most affected target" value={target?.[0] ?? '—'} valueColor={target ? colorOf(target[0]) : DIMMED} mono={!!target}
          sub={target ? `${plural(target[1], 'slow kick')} · ${formatPercent(target[1] / sum.count)} of all` : 'no slow kicks in this period'}
          icon={IconTargetArrow} color={PALETTE.volume}
        />
      ) : (
        <StatTile
          label="Successful" value={sum.attempts ? formatPercent(sum.successful / sum.attempts) : '—'} valueColor={sum.attempts ? undefined : DIMMED}
          sub={sum.attempts ? `${plural(sum.successful, 'transfer')} · ${plural(sum.otherFailures, 'other failure')}` : 'no recorded attempts in this period'}
          icon={IconCircleCheck} color={PALETTE.ok}
        />
      )}
    </SimpleGrid>
  );
}
