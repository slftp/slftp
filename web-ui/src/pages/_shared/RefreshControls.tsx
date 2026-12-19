import { ActionIcon, Switch, Tooltip } from '@mantine/core';
import { IconRefresh } from '@tabler/icons-react';
import { GLASS_TOOLTIP_STYLES } from '../../components/tooltip';
import { UpdatedAgo } from './UpdatedAgo';
import './RefreshControls.css';

export interface AutoRefresh {
  on: boolean;
  onChange: (on: boolean) => void;
  /** What the switch does, e.g. "Refreshes every 30 s". */
  hint: string;
}

// The same freshness controls on every statistics page, in the page header: when
// the figures were read, an optional auto-refresh switch and "refresh now".
// Pages that refresh themselves without a switch say so in `hint`.
export function RefreshControls({ updatedAt, onRefresh, refreshing = false, auto, hint = 'Refresh now', label = 'Refresh now' }: {
  updatedAt: number;
  onRefresh: () => void;
  refreshing?: boolean;
  auto?: AutoRefresh;
  hint?: string;
  /** Accessible name of the button. */
  label?: string;
}) {
  return (
    <div className="rf-controls">
      <UpdatedAgo updatedAt={updatedAt} />
      {auto && (
        <Tooltip label={auto.hint} multiline maw={260} withArrow styles={GLASS_TOOLTIP_STYLES} openDelay={300}>
          <Switch
            size="sm"
            className="rf-auto"
            checked={auto.on}
            onChange={(e) => auto.onChange(e.currentTarget.checked)}
            label={(
              <span className="rf-auto-label">
                {auto.on && <span className="rf-dot" aria-hidden="true" />}
                Auto-refresh
              </span>
            )}
          />
        </Tooltip>
      )}
      <Tooltip label={hint} multiline maw={260} withArrow styles={GLASS_TOOLTIP_STYLES}>
        <ActionIcon variant="default" size="lg" loading={refreshing} onClick={onRefresh} aria-label={label}>
          <IconRefresh size="1.2rem" />
        </ActionIcon>
      </Tooltip>
    </div>
  );
}
