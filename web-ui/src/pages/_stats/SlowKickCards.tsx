import type { KeyboardEvent } from 'react';
import { Card, Group, Stack, Text } from '@mantine/core';
import { IconArrowNarrowRight, IconChevronRight } from '@tabler/icons-react';
import { formatWhenMs } from '../_shared/format';
import { PALETTE } from '../../components/palette';
import { OutcomeBar } from './OutcomeBar';
import { SiteChip } from './SiteChip';
import { formatPercent, kickRate, kickRateColor, plural } from './slowKickData';
import type { SlowKickRoute } from './statsTypes';

function Figure({ label, value, color }: { label: string; value: number | null; color: string }) {
  return (
    <div>
      <Text size="0.625rem" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>{label}</Text>
      <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: value ? color : 'var(--mantine-color-dimmed)' }}>{value === null ? '—' : value.toLocaleString()}</Text>
    </div>
  );
}

// One card per route for phones. Without `onOpen` (a target is open already)
// the cards are plain.
export function SlowKickCards({ rows, colorOf, onOpen, focusRef }: {
  rows: SlowKickRoute[];
  colorOf: (name: string) => string;
  onOpen?: (target: string) => void;
  focusRef: (target: string, node: HTMLElement | null) => void;
}) {
  return (
    <div className="sd-cards">
      {rows.map((row) => {
        const rate = kickRate(row);
        const open = onOpen && (() => onOpen(row.targetSite));
        const onKey = (e: KeyboardEvent<HTMLDivElement>) => {
          if (e.target !== e.currentTarget || (e.key !== 'Enter' && e.key !== ' ')) return;
          e.preventDefault();
          open?.();
        };
        return (
          <Card
            key={JSON.stringify([row.sourceSite, row.targetSite])}
            radius="md" p="md" withBorder
            className={open ? 'vision-card sd-card' : 'vision-card'}
            role={open ? 'button' : undefined}
            tabIndex={open ? 0 : undefined}
            aria-label={open ? `${row.sourceSite} to ${row.targetSite}, show all routes to ${row.targetSite}` : undefined}
            ref={(node: HTMLDivElement | null) => { if (open) focusRef(row.targetSite, node); }}
            onClick={open}
            onKeyDown={open ? onKey : undefined}
          >
            <Stack gap="sm">
              <Group justify="space-between" wrap="nowrap" gap="sm">
                <div className="sd-route">
                  <SiteChip name={row.sourceSite} color={colorOf(row.sourceSite)} />
                  <IconArrowNarrowRight size={16} style={{ color: 'var(--primary-light)', flexShrink: 0 }} aria-label="to" />
                  <SiteChip name={row.targetSite} color={colorOf(row.targetSite)} />
                </div>
                <Group gap={6} wrap="nowrap">
                  <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: kickRateColor(rate) }} title="Kick rate">{rate === null ? '—' : formatPercent(rate)}</Text>
                  {open && <IconChevronRight size={16} style={{ opacity: 0.5 }} aria-hidden="true" />}
                </Group>
              </Group>
              <OutcomeBar row={row} />
              <div className="sd-card-grid">
                <Figure label="Slow kicks" value={row.count} color={PALETTE.badText} />
                <Figure label="Successful" value={row.attempts ? row.successful : null} color={PALETTE.okText} />
              </div>
              <Text size="xs" c="dimmed" ff="monospace">
                {row.attempts ? `${plural(row.attempts, 'attempt')} · ${plural(row.otherFailures, 'other failure')}` : 'no recorded attempts'}
                {row.legacyCount > 0 && ` · ${row.legacyCount.toLocaleString()} earlier`}
              </Text>
              {row.lastKickUnix !== null && <Text size="xs" c="dimmed">Last kick {formatWhenMs(row.lastKickUnix * 1000)}</Text>}
            </Stack>
          </Card>
        );
      })}
    </div>
  );
}
