import { Group, Text } from '@mantine/core';
import { useState } from 'react';

export interface MetricSample {
  at: number;
  value: number;
}

const WIDTH = 300;
const HEIGHT = 38;
const PADDING = 3;

export function MetricHistory({ label, samples, format, compact = false, maxGapMs = 15_000 }: {
  label: string;
  compact?: boolean;
  maxGapMs?: number;
  samples: MetricSample[];
  format: (value: number) => string;
}) {
  const [hoveredAt, setHoveredAt] = useState<number | null>(null);
  const first = samples[0];
  const last = samples.at(-1);
  const selected = samples.find(sample => sample.at === hoveredAt) ?? last;
  const timeRange = Math.max(1, (last?.at ?? 0) - (first?.at ?? 0));
  const max = Math.max(1, ...samples.map(sample => sample.value));
  const x = (sample: MetricSample) => samples.length === 1
    ? WIDTH - PADDING
    : PADDING + ((sample.at - first.at) / timeRange) * (WIDTH - 2 * PADDING);
  const y = (sample: MetricSample) => HEIGHT - PADDING - (sample.value / max) * (HEIGHT - 2 * PADDING);
  const path = samples.map((sample, index) => {
    const isAfterGap = index === 0 || sample.at - samples[index - 1].at > maxGapMs;
    return `${isAfterGap ? 'M' : 'L'}${x(sample)},${y(sample)}`;
  }).join(' ');

  return (
    <div>
      <Group justify={compact ? "flex-end" : "space-between"} gap="xs">
        {!compact && <Text size="sm" fw={600}>{label}</Text>}
        <Text size={compact ? "xs" : "sm"} c="dimmed">
          {selected ? `${new Date(selected.at).toLocaleTimeString()} · ${format(selected.value)}` : 'Waiting for samples'}
        </Text>
      </Group>
      {selected && (
        <svg
          viewBox={`0 0 ${WIDTH} ${HEIGHT}`}
          preserveAspectRatio="none"
          style={{ display: 'block', width: '100%', height: HEIGHT, color: 'var(--primary-light)' }}
          role="img"
          aria-label={`${label} history. Latest sample ${format(last!.value)}.`}
          onPointerMove={(event) => {
            const bounds = event.currentTarget.getBoundingClientRect();
            const pointerX = ((event.clientX - bounds.left) / bounds.width) * WIDTH;
            const nearest = samples.reduce((best, sample) =>
              Math.abs(x(sample) - pointerX) < Math.abs(x(best) - pointerX) ? sample : best
            );
            setHoveredAt(nearest.at);
          }}
          onPointerLeave={() => setHoveredAt(null)}
        >
          <path d={path} fill="none" stroke="currentColor" strokeWidth="2" vectorEffect="non-scaling-stroke" />
          <line x1={x(selected)} x2={x(selected)} y1={0} y2={HEIGHT} stroke="currentColor" opacity={0.25} />
          <circle cx={x(selected)} cy={y(selected)} r="2.5" fill="currentColor" />
        </svg>
      )}
    </div>
  );
}
