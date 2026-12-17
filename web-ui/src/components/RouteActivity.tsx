import { Badge, Group, Loader, Stack, Text } from '@mantine/core';
import { useId, useState, type CSSProperties } from 'react';
import { useQuery } from '@tanstack/react-query';
import { apiClient } from '../api/client';

interface RecentTransfer {
  SrcSite: string;
  DstSite: string;
  TsUnix: number;
}

const SAMPLE_SIZE = 100;

async function fetchRouteActivity(signal: AbortSignal) {
  const { data } = await apiClient.post('/ApiRacesService/GetRaces', {
    Page: 1,
    PageSize: SAMPLE_SIZE,
    SinceUnix: 0,
  }, { signal });
  const result = data.result?.[0] ?? data;
  const response = typeof result === 'string' ? JSON.parse(result) : result;
  if (response.enabled === false || response.error === 'stats disabled') return null;
  if (response.error || !Array.isArray(response.items)) throw new Error('Could not load race history');

  const transfers = (response.items as RecentTransfer[]).filter(row => row?.SrcSite && row?.DstSite);
  const routes = new Map<string, { src: string; dst: string; count: number }>();
  for (const { SrcSite: src, DstSite: dst } of transfers) {
    const key = JSON.stringify([src, dst]);
    const route = routes.get(key) ?? { src, dst, count: 0 };
    route.count++;
    routes.set(key, route);
  }

  return {
    routes: Array.from(routes.values()).sort((a, b) =>
      b.count - a.count || a.src.localeCompare(b.src) || a.dst.localeCompare(b.dst)).slice(0, 3),
    total: transfers.length,
    latestAt: Math.max(0, ...transfers.map(({ TsUnix }) => TsUnix || 0)),
    sampledAt: Math.floor(Date.now() / 1000),
  };
}

export function RouteActivity({ live }: { live: boolean }) {
  const { data, isLoading, isError } = useQuery({
    queryKey: ['dashboard-route-activity'],
    queryFn: ({ signal }) => fetchRouteActivity(signal),
    refetchInterval: live ? 30_000 : false,
  });

  const marker = useId();
  const [hovered, setHovered] = useState<number | null>(null);
  const routes = data?.routes ?? [];
  const sources = [...new Set(routes.map(route => route.src))];
  const targets = [...new Set(routes.map(route => route.dst))];
  const rowY = (index: number) => 12 + index * 19;
  const height = 24 + 19 * (Math.max(1, sources.length, targets.length) - 1);
  const selected = hovered === null ? undefined : routes[hovered];
  const active = live && data && data.latestAt > 0 && data.sampledAt - data.latestAt < 15 * 60;

  return (
    <Stack gap={5}>
      {isLoading && <Loader size="sm" aria-label="Loading recent transfers" />}
      {isError && (
        <Text size="xs" c="dimmed">
          {data?.total ? 'Could not refresh transfers. Showing the last loaded data.' : 'Could not load recent transfers.'}
        </Text>
      )}
      {!isError && data === null && <Text size="sm" c="dimmed">The stats database is disabled.</Text>}
      {!isError && data?.total === 0 && <Text size="sm" c="dimmed">No transfers recorded yet.</Text>}
      {data && data.total > 0 && (
        <>
          <Group justify="space-between" gap={4}>
            <Text size="xs" c="dimmed" fw={600}>Top routes</Text>
            <Badge variant="light" color="teal" size="sm" className="cb-mini-badge">
              Last {data.total} transfers
            </Badge>
          </Group>
          <div className="native-route-activity" style={{ '--route-map-height': `${height}px` } as CSSProperties}>
            <div aria-hidden="true">
              {sources.map(name => <Text key={name} title={name} size="xs" truncate>{name}</Text>)}
            </div>
            <svg viewBox={`0 0 140 ${height}`} preserveAspectRatio="none" role="img"
              aria-label={routes.map(({ src, dst, count }) => `${src} to ${dst}: ${count} transfers`).join(', ')}>
              <defs>
                <marker id={marker} viewBox="0 0 8 8" refX="8" refY="4"
                  markerWidth="4" markerHeight="4" orient="auto-start-reverse">
                  <path d="M0,0 L8,4 L0,8 Z" fill="context-stroke" />
                </marker>
              </defs>
              {routes.map(({ src, dst, count }, index) => {
                const y0 = rowY(sources.indexOf(src));
                const y1 = rowY(targets.indexOf(dst));
                const path = `M6,${y0} C64,${y0} 76,${y1} 133,${y1}`;
                const opacity = hovered === null ? 1 - index * 0.18 : hovered === index ? 1 : 0.25;
                return (
                  <g key={JSON.stringify([src, dst])} opacity={opacity}
                    onPointerEnter={() => setHovered(index)} onPointerLeave={() => setHovered(null)}>
                    <title>{src} → {dst} · {count} transfers</title>
                    <path d={path} fill="none" stroke="transparent" strokeWidth="10" />
                    <path d={path} fill="none" stroke="currentColor"
                      strokeWidth={2 + 3 * count / routes[0].count} markerEnd={`url(#${marker})`} />
                    {active && <path d={path} fill="none" stroke="white" strokeWidth="1.5"
                      pathLength="100" strokeDasharray="1 20" className="route-flow"
                      style={{ '--rm-gap': '21', '--rm-dur': `${2 + 0.5 * index}s` } as CSSProperties} />}
                  </g>
                );
              })}
              {sources.map((name, index) => <circle key={name} cx={3} cy={rowY(index)} r="2" className="route-node" />)}
              {targets.map((name, index) => <circle key={name} cx={137} cy={rowY(index)} r="2" className="route-node" />)}
            </svg>
            <div aria-hidden="true">
              {targets.map(name => <Text key={name} title={name} size="xs" truncate>{name}</Text>)}
            </div>
          </div>
          <Text size="xs" c="dimmed" truncate>
            {selected ? `${selected.src} → ${selected.dst} · ${selected.count} transfers · ${Math.round(100 * selected.count / data.total)}%`
              : `Most active: ${routes[0].src} → ${routes[0].dst}`}
          </Text>
        </>
      )}
    </Stack>
  );
}
