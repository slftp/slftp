import { PALETTE } from '../../components/palette';
import { useMemo, type CSSProperties } from 'react';
import { Box, Tooltip } from '@mantine/core';
import type { Site } from '../../api/client';
import { useIsFlat } from '../../context/ThemeContext';
import { HINT_TOOLTIP } from '../../components/tooltip';
import { useCountUpProgress, type CountUpIntro } from './countUp';

// Status strip for the Active Sites tile: one segment per site in name order,
// green = up, red = down, yellow = unknown, hollow = disabled. Hovering a
// segment names the site and its state.
//
// Rows hold at most STRIP_ROW_MAX segments; more sites wrap into evenly filled
// rows instead of being clipped. In the Vision intro the segments build up left
// to right on the Active Sites figure's count-up clock.
type SiteState = 'up' | 'unknown' | 'down' | 'disabled';

const stateOf = (status: Site['status']): SiteState => (
  status === 'UP' ? 'up' : status === 'DOWN' ? 'down' : status === 'DOWN_BY_USER' ? 'disabled' : 'unknown'
);

const SITE_STATE: Record<Exclude<SiteState, 'disabled'>, { color: string; label: string }> = {
  up: { color: PALETTE.ok, label: 'up' },
  unknown: { color: PALETTE.partial, label: 'unknown' },
  down: { color: PALETTE.bad, label: 'down' },
};
const STRIP_ROW_MAX = 30;

// Intro "laser": the strip fills column by column, so with several rows every
// row ignites together. --seg-i is the segment's column, --strip-shown the
// revealed column count; without an intro the fallback keeps every segment
// fully visible. A segment flashes brighter as it ignites (STRIP_FLASH, 1 → 0
// over --strip-flash-span columns) and settles to its normal glow.
const STRIP_REVEAL = 'clamp(0, calc(var(--strip-shown, 1000000) - var(--seg-i)), 1)';
const STRIP_FLASH = 'clamp(0, calc((var(--seg-i) + var(--strip-flash-span, 2) - var(--strip-shown, 1000000)) / var(--strip-flash-span, 2)), 1)';
// Laser halo while it ignites a column: the most urgent state in that column.
const LASER_PRIORITY: SiteState[] = ['down', 'unknown', 'up'];
const LASER_IDLE_HALO = PALETTE.idle;

export function SiteActivityStrip({ sites, isLight, intro }: {
  sites: Site[];
  isLight: boolean;
  intro: CountUpIntro;
}) {
  const isFlat = useIsFlat();
  const progress = useCountUpProgress('sites', intro, 100);
  const states = sites.map((site) => stateOf(site.status));
  const count = (state: SiteState) => states.filter((s) => s === state).length;
  const summary = `${count('up')} up, ${count('down')} down, ${count('unknown')} unknown, ${count('disabled')} disabled`;
  const rows = Math.ceil(sites.length / STRIP_ROW_MAX);
  const columns = Math.ceil(sites.length / rows);
  const multiRow = rows > 1;
  const flashSpan = Math.max(2, columns * 0.15);

  // Laser: white-hot core at the reveal front with a halo in the colour of the
  // column it is igniting; fades in at the start and glimmers out as the
  // eased count settles. Only during the Vision intro (progress is null else).
  let laser: { left: string; opacity: number; halo: string } | null = null;
  if (progress !== null) {
    const column = Math.min(columns - 1, Math.floor(columns * progress));
    const columnStates = states.filter((_, index) => index % columns === column);
    const urgent = LASER_PRIORITY.find((state) => columnStates.includes(state));
    laser = {
      left: `${progress * 100}%`,
      opacity: Math.max(0, Math.min(1, progress / 0.04, (1 - progress) / 0.15)),
      halo: urgent && urgent !== 'disabled' ? SITE_STATE[urgent].color : LASER_IDLE_HALO,
    };
  }

  // Built once per data/theme change, not per intro frame: the reveal runs on
  // the container's CSS variable, so the animation re-renders no segment.
  const segments = useMemo(() => {
    const hollow = isLight ? 'var(--mantine-color-gray-4)' : 'var(--mantine-color-dark-3)';
    return sites.map((site, index) => {
      const state = stateOf(site.status);
      const look = state === 'disabled' ? null : SITE_STATE[state];
      const label = `${site.name} · ${look ? look.label : 'disabled'}`;
      return (
        <Tooltip key={site.name} label={label} {...HINT_TOOLTIP}>
          <Box style={{
            '--seg-i': index % columns,
            height: multiRow ? 6 : 8,
            borderRadius: 2,
            backgroundColor: look ? look.color : 'transparent',
            boxShadow: !look
              ? `inset 0 0 0 1px ${hollow}`
              : !isFlat
                ? `0 0 calc(6px + 14px * ${STRIP_FLASH}) calc(3px * ${STRIP_FLASH}) color-mix(in srgb, ${look.color} 60%, transparent)`
                : 'none',
            filter: look && !isFlat ? `brightness(calc(1 + 0.9 * ${STRIP_FLASH}))` : undefined,
            opacity: STRIP_REVEAL,
            transform: `scaleY(calc(0.35 + 0.65 * ${STRIP_REVEAL}))`,
            // No box-shadow transition: the ignition flash follows the intro
            // clock frame by frame instead of trailing behind it.
            transition: 'background-color 0.4s ease',
          } as CSSProperties} />
        </Tooltip>
      );
    });
  }, [sites, isLight, isFlat, multiRow, columns]);

  return (
    <Box
      mt="sm"
      role="img"
      aria-label={summary}
      style={{
        position: 'relative',
        display: 'grid',
        gridTemplateColumns: `repeat(${columns}, minmax(0, 1fr))`,
        gap: multiRow ? 2 : 3,
        '--strip-shown': progress === null ? undefined : String(columns * progress),
        '--strip-flash-span': String(flashSpan),
      } as CSSProperties}
    >
      {segments}
      {laser && (
        <Box aria-hidden="true" style={{
          position: 'absolute', top: -4, bottom: -4, left: laser.left, width: 0,
          zIndex: 1, pointerEvents: 'none', opacity: laser.opacity,
        }}>
          {/* comet tail over the freshly ignited segments */}
          <Box style={{
            position: 'absolute', top: 4, bottom: 4, right: 0, width: 44, borderRadius: 2,
            background: `linear-gradient(90deg, transparent, color-mix(in srgb, ${laser.halo} 55%, transparent))`,
          }} />
          {/* white-hot core with a halo in the igniting column's colour */}
          <Box style={{
            position: 'absolute', top: 0, bottom: 0, left: -1, width: 2, borderRadius: 1,
            background: '#ffffff',
            boxShadow: `0 0 3px 1px #ffffff, 0 0 10px 3px ${laser.halo}, 0 0 22px 7px color-mix(in srgb, ${laser.halo} 50%, transparent)`,
            transition: 'box-shadow 0.12s linear',
          }} />
        </Box>
      )}
    </Box>
  );
}
