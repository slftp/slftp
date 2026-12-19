import type { ComponentType } from 'react';
import { Button, Group, Paper, Title } from '@mantine/core';
import { IconArrowDownLeft, IconArrowLeft, IconArrowUpRight, IconSettings } from '@tabler/icons-react';
import { Link } from 'react-router-dom';
import { formatSpeed } from '../_shared/format';
import { SpeedInfo } from '../_shared/SpeedInfo';
import { SiteChip } from './SiteChip';
import { IN_COLOR, OUT_COLOR } from './statsTypes';
import type { RaceSiteStats } from './statsTypes';

// Volumes, files and ratio are in the tiles above; this adds what they lack:
// the average and peak speed per direction. The speed keeps the direction
// colour: with one site in view there is nothing to rate it against (the
// overview and the route tables colour speeds against their median).
function SpeedMetric({ label, icon: Icon, color, avg, peak }: {
  label: string;
  icon: ComponentType<{ size?: number; style?: React.CSSProperties }>;
  color: string;
  avg?: number;
  peak?: number;
}) {
  const a = avg || 0;
  const p = peak || 0;
  return (
    <div className="sd-metric">
      <div className="sd-metric-label"><Icon size={14} style={{ color }} />{label}</div>
      <div className="sd-metric-value" style={{ color: a > 0 ? color : 'var(--mantine-color-dimmed)' }}>{a > 0 ? formatSpeed(a) : '—'}</div>
      <div className="sd-metric-sub">
        {a > 0 ? <span>average</span> : <span>no speed data</span>}
        {p > 0 && <span>peak <b>{formatSpeed(p)}</b></span>}
      </div>
    </div>
  );
}

// Heading of the selected site: back button, name and the speed figures.
export function SiteDetailHeader({ site, color, onBack, titleRef }: {
  site: RaceSiteStats;
  color: string;
  onBack: () => void;
  titleRef: (node: HTMLElement | null) => void;
}) {
  return (
    <Paper className="vision-card" p="md" radius="md">
      <Group justify="space-between" align="center" wrap="wrap" gap="md">
        <Group gap="sm" align="center">
          <Button variant="subtle" color="gray" size="xs" leftSection={<IconArrowLeft size={14} />} onClick={onBack}>All sites</Button>
          <SiteChip name={site.name} color={color} />
          <Title order={4} tabIndex={-1} ref={titleRef}>Site Details</Title>
        </Group>
        <Group gap="sm" align="center">
          <Button
            component={Link} to={`/sites/${encodeURIComponent(site.name)}`} variant="subtle" color="gray" size="xs"
            leftSection={<IconSettings size={14} />} title={`Open the settings of ${site.name}`}
          >
            Site settings
          </Button>
          <SpeedInfo />
        </Group>
      </Group>
      <div className="sd-metrics">
        <SpeedMetric label="Incoming speed" icon={IconArrowDownLeft} color={IN_COLOR} avg={site.inAvgSpeedKBs} peak={site.inPeakKBs} />
        <SpeedMetric label="Outgoing speed" icon={IconArrowUpRight} color={OUT_COLOR} avg={site.outAvgSpeedKBs} peak={site.outPeakKBs} />
      </div>
    </Paper>
  );
}
