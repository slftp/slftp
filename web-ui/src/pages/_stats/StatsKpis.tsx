import { Badge, Group, SimpleGrid, Text } from '@mantine/core';
import { IconArrowDownLeft, IconArrowsExchange, IconArrowUpRight, IconDatabase, IconFlame, IconGauge, IconScale, IconServer2 } from '@tabler/icons-react';
import { formatBytes, formatSpeed, getRatioMeta } from '../_shared/format';
import { BalanceBar } from '../_shared/Bars';
import { StatTile } from '../_shared/StatTile';
import { IN_COLOR, OUT_COLOR, type RaceSiteStats } from './statsTypes';

export type StatsTotals = {
  totalInBytes: number; totalOutBytes: number; totalInFiles: number; totalOutFiles: number;
  /** In + out: what the rows add up to, the base of each site's share. */
  totalBytes: number; totalFiles: number;
  /** Over all sites every transfer is incoming at one site and outgoing at another; this counts it once. */
  transferredBytes: number; transferredFiles: number;
};

const plural = (n: number, word: string) => `${n.toLocaleString()} ${word}${n === 1 ? '' : 's'}`;

// Volume-weighted average of the sites' receiving speeds: total bytes over total time.
function overallSpeed(sites: RaceSiteStats[]): number {
  let bytes = 0;
  let secs = 0;
  for (const s of sites) {
    const kbs = s.inAvgSpeedKBs || 0;
    if (kbs <= 0 || s.inBytes <= 0) continue;
    bytes += s.inBytes;
    secs += s.inBytes / (kbs * 1024);
  }
  return secs > 0 ? bytes / secs / 1024 : 0;
}

// All sites: in and out are the same transfers seen from both ends (their ratio is
// always 1), so the tiles show the volume once, how many sites took part, the
// typical speed and the busiest site. One site: its in, out, total and ratio.
export function StatsKpis({ totals, sites, allSites, colorOf }: {
  totals: StatsTotals;
  sites: RaceSiteStats[];
  allSites: boolean;
  colorOf: (name: string) => string;
}) {
  if (allSites) {
    const active = sites.filter((s) => s.inBytes + s.outBytes > 0);
    const busiest = active.reduce<RaceSiteStats | null>((b, s) => (!b || s.inBytes + s.outBytes > b.inBytes + b.outBytes ? s : b), null);
    const busiestShare = busiest && totals.totalBytes > 0 ? ((busiest.inBytes + busiest.outBytes) / totals.totalBytes) * 100 : 0;
    const speed = overallSpeed(sites);
    return (
      <SimpleGrid cols={{ base: 2, md: 4 }} spacing="sm">
        <StatTile label="Transferred" value={formatBytes(totals.transferredBytes, '0 B')} sub={`${plural(totals.transferredFiles, 'file')} · each transfer once`} icon={IconArrowsExchange} color="#8b5cf6" />
        <StatTile label="Active sites" value={`${active.length} / ${sites.length}`} sub="sites with transfers in this period" icon={IconServer2} color={IN_COLOR} />
        <StatTile
          label="Avg speed" value={speed > 0 ? formatSpeed(speed) : '—'} valueColor={speed > 0 ? undefined : 'var(--mantine-color-dimmed)'}
          sub={speed > 0 ? 'volume-weighted over all transfers' : 'no speed data in this period'} icon={IconGauge} color={OUT_COLOR}
        />
        <StatTile
          label="Busiest site" value={busiest?.name ?? '—'} valueColor={busiest ? colorOf(busiest.name) : 'var(--mantine-color-dimmed)'}
          sub={busiest ? `${busiestShare.toFixed(busiestShare < 10 ? 1 : 0)}% of the traffic · ${formatBytes(busiest.inBytes + busiest.outBytes)}` : 'no traffic in this period'}
          icon={IconFlame} color="var(--primary-light)" mono={!!busiest}
        />
      </SimpleGrid>
    );
  }

  const ratio = getRatioMeta(totals.totalInBytes, totals.totalOutBytes);
  const inPct = totals.totalBytes > 0 ? Math.round((totals.totalInBytes / totals.totalBytes) * 100) : 0;
  return (
    <SimpleGrid cols={{ base: 2, md: 4 }} spacing="sm">
      <StatTile label="Incoming" value={formatBytes(totals.totalInBytes)} sub={`${plural(totals.totalInFiles, 'file')} · uploaded to the site`} icon={IconArrowDownLeft} color={IN_COLOR} />
      <StatTile label="Outgoing" value={formatBytes(totals.totalOutBytes)} sub={`${plural(totals.totalOutFiles, 'file')} · downloaded from the site`} icon={IconArrowUpRight} color={OUT_COLOR} />
      <StatTile
        label="Total traffic" value={formatBytes(totals.totalBytes)} icon={IconDatabase} color="#8b5cf6"
        sub={<Group gap="xs"><Text size="0.625rem" c="dimmed">{plural(totals.totalFiles, 'file')}</Text><Badge variant="light" size="xs">in + out</Badge></Group>}
      />
      <StatTile
        label="Ratio (in/out)" value={ratio.label} valueColor={ratio.color} icon={IconScale} color="var(--primary-light)"
        sub={totals.totalBytes > 0 ? (
          <>
            <BalanceBar inBytes={totals.totalInBytes} outBytes={totals.totalOutBytes} inColor={IN_COLOR} outColor={OUT_COLOR} />
            <Text size="0.625rem" c="dimmed" mt={4}>{inPct}% in · {100 - inPct}% out</Text>
          </>
        ) : 'no traffic in this period'}
      />
    </SimpleGrid>
  );
}
