import { Alert, Group, Paper, SegmentedControl, Select, Text, Tooltip } from '@mantine/core';
import { IconAlertCircle, IconInfoCircle } from '@tabler/icons-react';
import { GLASS_TOOLTIP_STYLES, INFO_TOOLTIP_EVENTS } from '../../components/tooltip';
import type { Period } from './statsTypes';

const RETENTION_HINT = 'Results depend on the server\'s stats settings: retention (delete_after_days) and the min_filesize filter. With a short retention, Month and Year may hold less than expected.';
const SLOW_KICK_RETENTION_HINT = 'Slow-kick counts follow the stats database retention setting (delete_after_days).';

// Site picker, period switch and the retention hint.
export function StatsControls({ site, siteOptions, onSite, period, onPeriod, error, slowKicks }: {
  site: string;
  siteOptions: { value: string; label: string }[];
  onSite: (site: string) => void;
  period: Period;
  onPeriod: (period: Period) => void;
  error?: string;
  slowKicks: boolean;
}) {
  return (
    <Paper className="vision-card" p="md" radius="md">
      <div className="sd-controls">
        <div className="sd-controls-site">
          <Select label={slowKicks ? 'Target site' : 'Site'} data={siteOptions} value={site} onChange={(v) => onSite(v || '*')} searchable />
        </div>
        <div className="sd-controls-period">
          <Group gap={6} mb={4} wrap="nowrap">
            <Text size="sm" fw={500}>Period</Text>
            <Tooltip label={slowKicks ? SLOW_KICK_RETENTION_HINT : RETENTION_HINT} multiline w={280} withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
              <IconInfoCircle size={14} style={{ opacity: 0.6, cursor: 'help' }} aria-label="About the period and retention" />
            </Tooltip>
          </Group>
          <SegmentedControl
            fullWidth
            value={period}
            onChange={(v) => onPeriod(v as Period)}
            data={[{ value: 'DAY', label: 'Day' }, { value: 'MONTH', label: 'Month' }, { value: 'YEAR', label: 'Year' }]}
          />
        </div>
      </div>
      {error && (
        <Alert className="alert-glass-warn" mt="md" icon={<IconAlertCircle size="1rem" />} title="Stats Error" color="yellow">{error}</Alert>
      )}
    </Paper>
  );
}
