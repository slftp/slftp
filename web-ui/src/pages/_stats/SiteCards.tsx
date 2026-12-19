import type { KeyboardEvent } from 'react';
import { Card, Group, Stack, Text } from '@mantine/core';
import { IconChevronRight } from '@tabler/icons-react';
import { formatBytes, formatSpeed, getRatioMeta } from '../_shared/format';
import { BalanceBar } from '../_shared/Bars';
import { SiteChip } from './SiteChip';
import { IN_COLOR, OUT_COLOR, speedColor } from './statsTypes';
import type { RaceSiteStats } from './statsTypes';

function Speed({ kbs, median }: { kbs?: number; median: number }) {
  const v = kbs || 0;
  return <Text size="xs" ff="monospace" fw="var(--fw-bold)" style={{ color: v > 0 ? speedColor(v, median) : 'var(--mantine-color-dimmed)' }}>{v > 0 ? formatSpeed(v) : '—'}</Text>;
}

// One card per site for phones: the table has no room for eight columns there.
export function SiteCards({ sites, totalBytes, colorOf, inSpeedMedian, outSpeedMedian, onOpen, focusRef }: {
  sites: RaceSiteStats[];
  totalBytes: number;
  colorOf: (name: string) => string;
  inSpeedMedian: number;
  outSpeedMedian: number;
  onOpen: (name: string) => void;
  focusRef: (name: string, node: HTMLElement | null) => void;
}) {
  return (
    <div className="sd-cards">
      {sites.map((s) => {
        const total = s.inBytes + s.outBytes;
        const ratio = getRatioMeta(s.inBytes, s.outBytes);
        const share = totalBytes > 0 ? (total / totalBytes) * 100 : 0;
        const onKey = (e: KeyboardEvent<HTMLDivElement>) => {
          if (e.target !== e.currentTarget || (e.key !== 'Enter' && e.key !== ' ')) return;
          e.preventDefault();
          onOpen(s.name);
        };
        return (
          <Card
            key={s.name}
            radius="md" p="md" withBorder
            className="vision-card sd-card"
            role="button"
            tabIndex={0}
            aria-label={`Show details for ${s.name}`}
            ref={(node: HTMLDivElement | null) => focusRef(s.name, node)}
            onClick={() => onOpen(s.name)}
            onKeyDown={onKey}
          >
            <Stack gap="sm">
              <Group justify="space-between" wrap="nowrap" gap="sm">
                <div style={{ minWidth: 0 }}><SiteChip name={s.name} color={colorOf(s.name)} /></div>
                <Group gap={6} wrap="nowrap">
                  <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: ratio.color }} title="Ratio (in/out)">{ratio.label}</Text>
                  <IconChevronRight size={16} style={{ opacity: 0.5 }} aria-hidden="true" />
                </Group>
              </Group>
              <div>
                <Group justify="space-between" align="baseline" wrap="nowrap">
                  <Text fw="var(--fw-heavy)" ff="monospace" size="lg">{formatBytes(total, '0 B')}</Text>
                  <Text size="xs" c="dimmed" ff="monospace">{share >= 0.1 ? `${share.toFixed(share < 10 ? 1 : 0)}%` : ''}</Text>
                </Group>
                <div style={{ marginTop: 6 }}>
                  <BalanceBar inBytes={s.inBytes} outBytes={s.outBytes} inColor={IN_COLOR} outColor={OUT_COLOR} />
                </div>
              </div>
              <div className="sd-card-grid">
                <div>
                  <Text size="0.625rem" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>Incoming</Text>
                  <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: IN_COLOR }}>{formatBytes(s.inBytes)}</Text>
                  <Speed kbs={s.inAvgSpeedKBs} median={inSpeedMedian} />
                </div>
                <div>
                  <Text size="0.625rem" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>Outgoing</Text>
                  <Text size="sm" fw="var(--fw-bold)" ff="monospace" style={{ color: OUT_COLOR }}>{formatBytes(s.outBytes)}</Text>
                  <Speed kbs={s.outAvgSpeedKBs} median={outSpeedMedian} />
                </div>
              </div>
              <Text size="xs" c="dimmed" ff="monospace">{s.inFiles.toLocaleString()} in / {s.outFiles.toLocaleString()} out files</Text>
            </Stack>
          </Card>
        );
      })}
    </div>
  );
}
