import { Tooltip } from '@mantine/core';
import { IconInfoCircle } from '@tabler/icons-react';
import { GLASS_TOOLTIP_STYLES, SPEED_HINT, INFO_TOOLTIP_EVENTS } from '../../components/tooltip';

// Small info dot (ⓘ) with the speed-aggregation explanation on hover. Shared by
// the Races page and the Stats (DB) page; `extra` appends a page-specific note.
export function SpeedInfo({ extra }: { extra?: string } = {}) {
  return (
    <Tooltip label={extra ? `${SPEED_HINT} ${extra}` : SPEED_HINT} multiline w={300} withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
      <IconInfoCircle size={13} style={{ opacity: 0.55, cursor: 'help', flexShrink: 0 }} />
    </Tooltip>
  );
}
