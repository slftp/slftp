import { useMemo, useState } from 'react';
import { Alert, Button, Group, Paper, SegmentedControl, Text } from '@mantine/core';
import { IconAlertTriangle, IconChevronDown, IconChevronUp } from '@tabler/icons-react';
import { formatBytes } from '../_shared/format';
import { topGroups, type RaceLine } from '../_shared/raceLines';
import { activitySummary } from './raceAggregate';
import { formatSpan } from './raceFormat';
import { SectionBadge } from './RaceCells';
import { RECENT_LINES } from './raceApi';
import './Races.css';

// Live side of the page: how busy racing is right now and the busiest routes
// or sections, both over the newest transfers (independent of the period).
export function ActivityPanel({ lines, nowMs, error }: { lines: RaceLine[]; nowMs: number; error?: unknown }) {
  const [by, setBy] = useState<'route' | 'section'>('route');
  const [showAll, setShowAll] = useState(false);
  const groups = useMemo(() => topGroups(lines, by, 9999), [lines, by]);
  const activity = useMemo(() => activitySummary(lines, nowMs), [lines, nowMs]);
  const shown = showAll ? groups : groups.slice(0, 3);
  const maxCount = Math.max(1, ...groups.map((g) => g.count));
  const basis = `Latest ${lines.length.toLocaleString()} transfers${lines.length >= RECENT_LINES ? ' (load limit)' : ''}${activity.span > 0 ? ` · ${formatSpan(activity.span)}` : ''}`;

  return (
    <Paper className="vision-card" p="md" radius="md">
      <Group justify="space-between" align="flex-start" gap="sm" mb="sm">
        <div>
          <Text size="xs" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>Recent activity</Text>
          {lines.length > 0 && (activity.idle ? (
            <Group gap={6} mt={4} wrap="nowrap">
              <IconAlertTriangle size={16} className="ra-idle" />
              <Text size="sm" fw="var(--fw-bold)" className="ra-idle">No transfer in the last hour</Text>
            </Group>
          ) : (
            <Text size="sm" mt={4}>
              <b className="ra-num">{activity.atLeast ? '≥ ' : ''}{activity.count.toLocaleString()}</b> transfers in the last {activity.label}
            </Text>
          ))}
          <Text size="xs" c="dimmed">{basis}</Text>
        </div>
        <SegmentedControl size="xs" value={by} onChange={(v) => { setBy(v === 'section' ? 'section' : 'route'); setShowAll(false); }} data={[{ label: 'Routes', value: 'route' }, { label: 'Sections', value: 'section' }]} />
      </Group>

      {error ? (
        <Alert color="red" variant="light" icon={<IconAlertTriangle size="1rem" />}>Recent transfers could not be loaded: {error instanceof Error ? error.message : 'unknown error'}</Alert>
      ) : groups.length === 0 ? (
        <Text size="sm" c="dimmed" ta="center" py="lg">No race transfers recorded yet.</Text>
      ) : (
        <>
          <div className="ra-groups" data-all={showAll || undefined} role="table" aria-label={`Busiest ${by === 'route' ? 'routes' : 'sections'}`}>
            <div className="ra-group ra-group-head" role="row">
              <span role="columnheader">{by === 'route' ? 'Route' : 'Section'}</span>
              <span aria-hidden="true" />
              <span role="columnheader">Transfers</span>
              <span role="columnheader">Volume</span>
            </div>
            {shown.map((g) => (
              <div key={g.name} className="ra-group" role="row">
                <span role="cell" className="ra-group-name">{by === 'section' ? <SectionBadge section={g.name} /> : <span className="ra-route-name">{g.name}</span>}</span>
                <span className="ra-group-bar" aria-hidden="true"><i style={{ width: `${(g.count / maxCount) * 100}%` }} /></span>
                <span role="cell" className="ra-num">{g.count.toLocaleString()}</span>
                <span role="cell" className="ra-num ra-dim">{formatBytes(g.volume)}</span>
              </div>
            ))}
          </div>
          {groups.length > 3 && (
            <Button
              mt="xs" variant="subtle" color="gray" size="compact-sm"
              rightSection={showAll ? <IconChevronUp size={14} /> : <IconChevronDown size={14} />}
              onClick={() => setShowAll((s) => !s)}
            >
              {showAll ? 'Show top 3' : `Show all ${groups.length}`}
            </Button>
          )}
        </>
      )}
    </Paper>
  );
}
