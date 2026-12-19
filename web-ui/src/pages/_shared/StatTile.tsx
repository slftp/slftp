import { tint } from '../../components/palette';
import type { ComponentType, CSSProperties, PointerEvent, ReactNode } from 'react';
import { Group, Paper, Text } from '@mantine/core';
import { useReducedMotion } from '@mantine/hooks';
import { useIsFlat, useIsMono } from '../../context/ThemeContext';
import { DISPLAY_NUM } from './numStyle';
import './StatTile.css';

// Vision: the pointer light of StatTile.css follows the mouse. Only CSS
// variables change, so moving the mouse never re-renders the tile.
function followPointer(event: PointerEvent<HTMLDivElement>) {
  if (event.pointerType !== 'mouse') return;
  const el = event.currentTarget;
  const bounds = el.getBoundingClientRect();
  el.style.setProperty('--spot-x', `${event.clientX - bounds.left}px`);
  el.style.setProperty('--spot-y', `${event.clientY - bounds.top}px`);
}

// KPI tile, styled like the statistics pages (glass card + corner light + icon).
// Figures use the Dashboard's number style (Inter, tabular); `mono` keeps a
// name or identifier value (busiest site, top section) in the monospace face.
export function StatTile({ label, value, sub, icon: Icon, color: tileColor, valueColor, mono = false }: {
  label: string;
  value: ReactNode;
  sub?: ReactNode;
  icon: ComponentType<{ size?: number | string; color?: string }>;
  color: string;
  valueColor?: string;
  mono?: boolean;
}) {
  const isFlat = useIsFlat();
  const isMono = useIsMono();
  const reduceMotion = useReducedMotion();
  const spotlight = !isFlat && !reduceMotion;
  // Dark and Light: neutral icon chip; the value keeps a status colour if it
  // has one. Graphite tints the chip, Vision adds the corner light and edge.
  const color = isMono ? 'var(--text-muted)' : tileColor;
  const chip = isMono
    ? { background: 'var(--bg-card-secondary)', border: '1px solid var(--border)' }
    : { background: tint(color, 13), border: `1px solid ${tint(color, 33)}` };
  return (
    <Paper
      className="vision-card hover-lift stat-tile" p="md" radius="md"
      onPointerEnter={spotlight ? followPointer : undefined}
      onPointerMove={spotlight ? followPointer : undefined}
      style={{ position: 'relative', overflow: 'hidden', isolation: 'isolate', '--tile-color': color } as CSSProperties}
    >
      {!isFlat && (
        // Vision: a soft light in the tile colour from the top-right corner
        // and a fine light edge along the top, like glass catching light.
        // No shaped blob: it read as a cheap glow and competed with the figure.
        <>
          <div aria-hidden style={{
            position: 'absolute', inset: 0, zIndex: -1, pointerEvents: 'none',
            background: `radial-gradient(circle at 100% 0%, color-mix(in srgb, ${color} 9%, transparent), transparent 62%)`,
          }} />
          <div aria-hidden style={{
            position: 'absolute', top: 0, left: 0, right: 0, height: 1, zIndex: -1, pointerEvents: 'none',
            background: `linear-gradient(90deg, transparent, color-mix(in srgb, ${color} 35%, rgba(255, 255, 255, 0.4)) 70%, transparent)`,
            opacity: 0.55,
          }} />
        </>
      )}
      <Group justify="space-between" align="center" mb={10} wrap="nowrap">
        <Text size="xs" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.06em' }}>{label}</Text>
        <div style={{ display: 'flex', alignItems: 'center', justifyContent: 'center', width: '1.875rem', height: '1.875rem', borderRadius: '0.5625rem', ...chip, flexShrink: 0 }}>
          <Icon size="1rem" color={color} />
        </div>
      </Group>
      <Text
        size="1.4375rem" fw={mono ? 'var(--fw-heavy)' : 'var(--fw-bold)'} ff={mono ? 'monospace' : undefined} lh={1.15}
        style={{ ...(mono ? null : DISPLAY_NUM), wordBreak: 'break-word', color: valueColor }}
      >
        {value}
      </Text>
      {sub && <Text size="0.6875rem" c="dimmed" mt={4} lh={1.35} component="div">{sub}</Text>}
    </Paper>
  );
}
