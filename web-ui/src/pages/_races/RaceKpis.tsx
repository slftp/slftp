import { SimpleGrid } from '@mantine/core';
import { IconBolt, IconDatabase, IconFolder, IconPackages } from '@tabler/icons-react';
import { formatBytes, formatSpeed } from '../_shared/format';
import { StatTile } from '../_shared/StatTile';
import type { periodKpis } from './raceAggregate';

// Figures of the release list. With more pages on the server they cover the
// releases loaded so far, marked with "+".
export function RaceKpis({ kpis, more, scope }: { kpis: ReturnType<typeof periodKpis>; more: boolean; scope: string }) {
  const plus = more ? '+' : '';
  const basis = more ? `${scope} · loaded so far` : scope;
  return (
    <SimpleGrid cols={{ base: 2, md: 4 }} spacing="sm">
      <StatTile label="Releases" value={`${kpis.releases.toLocaleString()}${plus}`} sub={scope} icon={IconPackages} color="#3b82f6" />
      <StatTile label="Volume" value={`${formatBytes(kpis.volume)}${plus}`} sub={basis} icon={IconDatabase} color="#8b5cf6" />
      <StatTile label="Avg speed" value={kpis.avgSpeed > 0 ? formatSpeed(kpis.avgSpeed) : '—'} sub="weighted by volume" icon={IconBolt} color="#10b981" />
      <StatTile
        label="Top section"
        value={kpis.topSection || '—'}
        sub={kpis.topSection ? `${kpis.topSectionCount.toLocaleString()} ${kpis.topSectionCount === 1 ? 'release' : 'releases'}` : undefined}
        icon={IconFolder}
        color="#f59e0b"
        mono={!!kpis.topSection}
      />
    </SimpleGrid>
  );
}
