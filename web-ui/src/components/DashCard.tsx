import { useId, useState, useEffect, useRef, type CSSProperties, type ElementType, type MouseEvent as ReactMouseEvent, type PointerEvent, type ReactNode } from 'react';
import { Badge, Box, Group, Text, ThemeIcon, Tooltip } from '@mantine/core';
import { IconArrowUpRight } from '@tabler/icons-react';
import { useReducedMotion } from '@mantine/hooks';
import { useIsFlat, useIsMono } from '../context/ThemeContext';
import { PALETTE } from './palette';
import { GLASS_TOOLTIP_STYLES } from './tooltip';

// Landing trace: the card outline as an SVG path, 1px inside the edge so the
// 2px stroke hugs it, along the 20px rounded border (19px padding-box radius).
// Starts top left, clockwise.
// The perimeter is computed here and dashes use real pixels: mobile browsers
// do not reliably scale stroke-dashoffset by pathLength, which left the comet
// stuck at its start point.
function tracePath(w: number, h: number, i = 1): { d: string; length: number } {
  const r = 18;
  return {
    d: `M${i + r},${i} H${w - i - r} A${r},${r} 0 0 1 ${w - i},${i + r} V${h - i - r} `
      + `A${r},${r} 0 0 1 ${w - i - r},${h - i} H${i + r} A${r},${r} 0 0 1 ${i},${h - i - r} `
      + `V${i + r} A${r},${r} 0 0 1 ${i + r},${i} Z`,
    length: 2 * (w - 2 * i - 2 * r) + 2 * (h - 2 * i - 2 * r) + 2 * Math.PI * r,
  };
}

// Card tilt: the hovered card leans slightly away from the pointer side,
// like a pane being pressed there. Kept small: a few degrees read as depth,
// more as a gimmick (and soften the text and show the blur's seams).
const TILT_MAX_DEG = 3;
const TILT_PERSPECTIVE_PX = 1100;

// Comet built from front-aligned dashes (lengths as fractions of the outline):
// a faint long tail, a soft body and a light head in the tile colour, kept
// gentle so the power-on beat glows rather than flashes.
const TRACE_LAYERS = [
  { len: 0.18, width: 1.5, opacity: 0.14, head: false },
  { len: 0.07, width: 1.5, opacity: 0.32, head: false },
  { len: 0.02, width: 1.75, opacity: 0.7, head: true },
] as const;

// Card pulse length; matches the keyframes' duration in Dashboard.css.
const PULSE_MS = 900;

// Shared KPI tile for the cbftp dashboard-style pages (Dashboard, Monitor, …).
// Vision shows the glassy blur, gradient top-edge and hover glow/lift; the
// flat themes reduce all of that to a plain card. The per-tile accent tint
// (from the icon colour) gives the grid colour variety against the neutral
// page panel.
export function DashCard({ label, icon: Icon, color: tileColor, children, isLight, onClick, pulse, actionLabel, sourceBadge, alert }: {
  label: string;
  icon: ElementType;
  color: string;
  children: ReactNode;
  isLight: boolean;
  // When set, the whole tile becomes an accessible button that deep-links to a
  // cbftp tab (adds pointer cursor + keyboard activation). Omit for static tiles.
  onClick?: () => void;
  actionLabel?: string;
  sourceBadge?: string;
  // Incrementing counter — each bump triggers a brief border-glow pulse (Vision only).
  pulse?: number;
  // A live problem the tile shows at a glance (_dashboard/tileAlerts.ts):
  // frame, glow and a short note in the status colour; quiet otherwise.
  alert?: { tone: 'bad' | 'warn'; label: string };
}) {
  const valueId = useId();
  const [isHovered, setIsHovered] = useState(false);
  const isFlat = useIsFlat();
  // Dark and Light are monochrome: the tile colour turns grey (tint, icon
  // chip and link arrow); Graphite and Vision keep the tile's own colour.
  const isMono = useIsMono();
  const color = isMono ? (isLight ? '#6b7078' : '#9aa0ab') : tileColor;
  const reduceMotion = useReducedMotion();

  // --- pulse animation via DOM class toggle (no render-phase state) ---
  const cardRef = useRef<HTMLDivElement>(null);
  // Last pulse counter seen, so only a real bump pulses (not mount, theme or
  // colour changes).
  const lastPulse = useRef(pulse);

  useEffect(() => {
    if (pulse === lastPulse.current) return;
    lastPulse.current = pulse;
    if (pulse === undefined || isFlat || reduceMotion) return;
    const el = cardRef.current;
    if (!el) return;
    // Bind the card's accent colour so each tile pulses in its own colour
    // (falls back to a neutral violet if the CSS var is unset).
    el.style.setProperty('--pulse-clr', color);
    el.classList.add('dashcard-pulse');
    const end = () => el.classList.remove('dashcard-pulse');
    const t = setTimeout(end, PULSE_MS + 20);
    // A theme or colour change mid-pulse ends it rather than leaving the class.
    return () => { clearTimeout(t); end(); };
  }, [pulse, isFlat, reduceMotion, color]);

  // The flat themes need some tint for contrast against the flat panel, but
  // a light one, the same in each of them. In Vision a tile rests with a
  // light in the tile colour from the top-right corner and a soft glow around
  // it, both stronger on hover; the glass is frosted and slightly see-through
  // (the drifting background shows through the blur).
  const glassBgTintPct = isFlat ? 3 : isHovered ? 11 : 3;
  const glassBorderTintPct = isFlat ? 7 : isHovered ? 27 : 9;
  const glassBase = 'color-mix(in srgb, var(--bg-primary) 78%, transparent)';
  const glassSurface = `radial-gradient(circle at 92% 12%, color-mix(in srgb, ${color} ${isHovered ? 16 : 11}%, transparent), transparent 40%), `
    + `linear-gradient(155deg, color-mix(in srgb, ${color} ${glassBgTintPct}%, ${glassBase}) 0%, ${glassBase} 72%)`;
  // An alert takes over the frame, the glow and the top line from the tile colour.
  const alertColor = alert ? (alert.tone === 'bad' ? PALETTE.bad : PALETTE.warn) : undefined;
  const alertText = alert ? (alert.tone === 'bad' ? PALETTE.badText : PALETTE.warnText) : undefined;
  const glowColor = alertColor ?? color;
  const glassFrame = alertColor
    ? `color-mix(in srgb, ${alertColor} ${isHovered ? 75 : 60}%, var(--border))`
    : `color-mix(in srgb, ${color} ${glassBorderTintPct}%, var(--border))`;
  // Vision: depth from a dark, soft shadow and a fine light edge on top of the
  // glass; the tile colour only breathes faintly around it (a halo carries
  // meaning only for an alert).
  const glassShadow = isFlat
    ? 'var(--shadow-sm, 0 4px 12px rgba(0,0,0,0.1))'
    : isHovered
      ? `inset 0 1px 0 rgba(255, 255, 255, 0.07), 0 18px 36px -18px rgba(0, 0, 0, 0.85), 0 0 22px -8px color-mix(in srgb, ${glowColor} ${alertColor ? 45 : 10}%, transparent)`
      : `inset 0 1px 0 rgba(255, 255, 255, 0.05), 0 12px 28px -16px rgba(0, 0, 0, 0.75), 0 0 16px -6px color-mix(in srgb, ${glowColor} ${alertColor ? 38 : 9}%, transparent)`;

  // One fixed function list in every state, so the lift and the tilt
  // interpolate per function instead of through a matrix. The flat themes and
  // reduced motion neither lift nor tilt.
  const cardTransform = !isFlat && !reduceMotion
    ? `perspective(${TILT_PERSPECTIVE_PX}px) translate(0px, ${isHovered ? -2 : 0}px) rotateX(var(--tilt-rx, 0deg)) rotateY(var(--tilt-ry, 0deg))`
    : 'translate(0, 0)';

  // Vision pointer spotlight: a soft light in the tile colour follows the mouse
  // across the surface and lights the nearby edge. The flat themes stay plain;
  // reduced motion and touch keep the static hover look. Keyboard focus shows
  // the light at its resting position near the top.
  const spotlight = !isFlat && !reduceMotion;
  const spotlightPct = 14;
  const spotlightAt = 'at var(--spot-x, 50%) var(--spot-y, 25%)';
  // The card tilts toward the pointer; the flat themes and reduced motion stay still.
  const tilt = spotlight;
  const followPointer = (event: PointerEvent<HTMLDivElement>) => {
    if (event.pointerType !== 'mouse') return;
    const el = event.currentTarget;
    const bounds = el.getBoundingClientRect();
    const x = event.clientX - bounds.left;
    const y = event.clientY - bounds.top;
    // Paint-only CSS variables: following the pointer does not re-render the card.
    el.style.setProperty('--spot-x', `${x}px`);
    el.style.setProperty('--spot-y', `${y}px`);
    if (tilt && bounds.width > 0 && bounds.height > 0) {
      const nx = Math.max(-1, Math.min(1, (x / bounds.width) * 2 - 1));
      const ny = Math.max(-1, Math.min(1, (y / bounds.height) * 2 - 1));
      el.style.setProperty('--tilt-rx', `${(-ny * TILT_MAX_DEG).toFixed(2)}deg`);
      el.style.setProperty('--tilt-ry', `${(nx * TILT_MAX_DEG).toFixed(2)}deg`);
    }
  };
  const leaveCard = (event: ReactMouseEvent<HTMLDivElement>) => {
    setIsHovered(false);
    // Dropping the variables lets the card ease back to flat.
    event.currentTarget.style.removeProperty('--tilt-rx');
    event.currentTarget.style.removeProperty('--tilt-ry');
  };

  // The landing trace belongs to the entrance: armed only when the card opens
  // in Vision, removed once it has run or once the effects go off, so a later
  // change into Vision cannot set it off again.
  const [traceArmed, setTraceArmed] = useState(spotlight);
  if (traceArmed && !spotlight) setTraceArmed(false);

  // The trace path needs the card's pixel size (padding box). ResizeObserver
  // reports it on observe and again only when the layout changes.
  const [traceBox, setTraceBox] = useState<{ w: number; h: number } | null>(null);
  useEffect(() => {
    const el = cardRef.current;
    if (!traceArmed || !el) return;
    const observer = new ResizeObserver(() => {
      const w = el.clientWidth;
      const h = el.clientHeight;
      setTraceBox((prev) => (prev && prev.w === w && prev.h === h ? prev : { w, h }));
    });
    observer.observe(el);
    return () => observer.disconnect();
  }, [traceArmed]);
  const outline = traceBox ? tracePath(traceBox.w, traceBox.h) : null;

  return (
    // Static hit area: hover and pointer tracking live on a box that never
    // rotates, so a tilted card cannot slip out from under the pointer and
    // flicker at its edges. The tilt variables inherit down to the card.
    <Box
      onMouseEnter={() => setIsHovered(true)}
      onMouseLeave={leaveCard}
      onPointerEnter={spotlight ? followPointer : undefined}
      onPointerMove={spotlight ? followPointer : undefined}
      style={{ height: '100%', position: 'relative' }}
    >
      <Box
        ref={cardRef}
        onFocus={() => setIsHovered(true)}
        onBlur={() => setIsHovered(false)}
        onClick={onClick}
        role={onClick ? 'button' : undefined}
        tabIndex={onClick ? 0 : undefined}
        // The name says which tile and where it leads (several tiles open the
        // same tab); the description reads the figures, which a button's
        // children would otherwise hide from screen readers.
        aria-label={onClick ? `${label}${alert ? ` (${alert.label})` : ''}, ${(actionLabel ?? `Open ${label}`).replace(/^Open/, 'open')}` : undefined}
        aria-describedby={onClick ? valueId : undefined}
        onKeyDown={onClick ? (e) => {
          if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); onClick(); }
        } : undefined}
        style={{
          cursor: onClick ? 'pointer' : undefined,
          // Dark and Light: a plain surface. Graphite keeps a faint tile tint,
          // Vision the full glass.
          background: isMono
            ? 'var(--bg-primary)'
            : isFlat
              ? `linear-gradient(155deg, color-mix(in srgb, ${color} ${glassBgTintPct}%, var(--bg-primary)) 0%, var(--bg-primary) 72%)`
              : glassSurface,
          ...(isFlat ? null : {
            backdropFilter: 'blur(var(--fx-blur-sm))',
            WebkitBackdropFilter: 'blur(var(--fx-blur-sm))',
          }),
          borderRadius: '20px',
          border: `1px solid ${glassFrame}`,
          boxShadow: glassShadow,
          transform: cardTransform,
          transition: reduceMotion ? 'none' : 'all 0.3s cubic-bezier(0.25, 0.8, 0.25, 1)',
          position: 'relative',
          zIndex: 1,
          overflow: 'hidden',
          height: '100%',
          display: 'flex',
          flexDirection: 'column',
          isolation: 'isolate',
        } as CSSProperties}
      >
        {!isFlat && (
          <Box
            className="dashcard-accent"
            aria-hidden="true"
            style={{
              // A hairline of light along the top edge, brightest at the centre.
              position: 'absolute', top: 0, left: 0, right: 0, height: '1px',
              background: `linear-gradient(90deg, transparent 6%, color-mix(in srgb, ${glowColor} 85%, #ffffff) 50%, transparent 94%)`,
              opacity: isHovered || alertColor ? 1 : 0.6,
              transition: 'opacity 0.3s ease',
            }}
          />
        )}
        {spotlight && (
          <Box aria-hidden="true" style={{
            position: 'absolute', inset: 0, zIndex: 1, pointerEvents: 'none',
            background: `radial-gradient(circle 15rem ${spotlightAt}, color-mix(in srgb, ${color} ${spotlightPct}%, transparent), transparent 72%)`,
            opacity: isHovered ? 1 : 0,
            transition: 'opacity 0.35s ease',
          }} />
        )}
        {spotlight && (
          // 1px ring just inside the border (overflow clips the border box itself),
          // masked to the ring and lit only near the pointer.
          <Box aria-hidden="true" style={{
            position: 'absolute', inset: 0, zIndex: 1, pointerEvents: 'none',
            padding: 1, borderRadius: 19,
            // Light, not colour: the tile colour lifted towards white, softly.
            background: `radial-gradient(circle 9rem ${spotlightAt}, color-mix(in srgb, color-mix(in srgb, ${color} 55%, #ffffff) 42%, transparent), transparent 70%)`,
            mask: 'linear-gradient(#000 0 0) content-box, linear-gradient(#000 0 0)',
            maskComposite: 'exclude',
            opacity: isHovered ? 1 : 0,
            transition: 'opacity 0.35s ease',
          }} />
        )}
        {traceArmed && traceBox && outline && (
          // One-off landing trace: a comet of light in the tile colour runs once
          // along the card outline at constant speed, on all cards together once
          // the grid has landed, then fades and leaves the card. The wrapper's
          // drop-shadow adds the glow; content stays untouched. Keyframes and
          // the flat-theme/reduced-motion guards live in the Dashboard stylesheet.
          <Box aria-hidden="true" className="dashcard-trace-glow" onAnimationEnd={() => setTraceArmed(false)} style={{
            position: 'absolute', inset: 0, zIndex: 1, pointerEvents: 'none',
            filter: `drop-shadow(0 0 2px color-mix(in srgb, ${color} 70%, transparent)) drop-shadow(0 0 5px color-mix(in srgb, ${color} 25%, transparent))`,
          }}>
            <svg width={traceBox.w} height={traceBox.h} style={{ position: 'absolute', inset: 0, overflow: 'visible' }}>
              {TRACE_LAYERS.map((layer) => {
                const dash = layer.len * outline.length;
                return (
                  <path
                    key={layer.len}
                    className="dashcard-trace-seg"
                    d={outline.d}
                    fill="none"
                    strokeWidth={layer.width}
                    strokeLinecap={layer.head ? 'round' : 'butt'}
                    strokeLinejoin="round"
                    strokeDasharray={`${dash} ${outline.length - dash}`}
                    style={{
                      '--trace-len': `${dash}px`,
                      '--trace-total': `${outline.length}px`,
                      stroke: layer.head ? `color-mix(in srgb, ${color} 75%, #ffffff)` : color,
                      strokeOpacity: layer.opacity,
                    } as CSSProperties}
                  />
                );
              })}
            </svg>
          </Box>
        )}

        <Box px="xl" py="sm" style={{ flex: 1, display: 'flex', flexDirection: 'column', position: 'relative', zIndex: 2 }}>
          <Group justify="space-between" align="flex-start" mb="xs">
            <Group gap={6} wrap="nowrap" align="center" style={{ minWidth: 0 }}>
              <Text size="xs" c="dimmed" tt="uppercase" fw="var(--fw-bold)" style={{ letterSpacing: '0.1em', flexShrink: 0 }}>
                {label}
              </Text>
              {alert && alertColor && (
                <span
                  className="dashcard-alert"
                  title={alert.label}
                  style={{
                    color: alertText,
                    background: `color-mix(in srgb, ${alertColor} 14%, transparent)`,
                    border: `1px solid color-mix(in srgb, ${alertColor} 45%, transparent)`,
                  }}
                >
                  {alert.label}
                </span>
              )}
              {sourceBadge && (
                <Badge
                  size="xs"
                  radius="sm"
                  variant="light"
                  color="gray"
                  className="cb-mini-badge"
                  style={{ textTransform: 'uppercase', letterSpacing: '0.07em', fontWeight: 'var(--fw-bold)' }}
                >
                  {sourceBadge}
                </Badge>
              )}
            </Group>
            <Group gap={6} wrap="nowrap">
              {onClick && (
                <Tooltip
                  label={actionLabel ?? `Open ${label}`}
                  withArrow
                  openDelay={250}
                  styles={GLASS_TOOLTIP_STYLES}
                  events={{ hover: true, focus: true, touch: false }}
                >
                  <ThemeIcon
                    size="sm"
                    radius="xl"
                    variant="light"
                    color={color}
                    aria-hidden="true"
                    style={{
                      opacity: isHovered ? 1 : 0.55,
                      transform: !isFlat && !reduceMotion && isHovered ? 'translate(1px, -1px)' : 'none',
                      transition: 'opacity 0.2s ease, transform 0.2s ease',
                    }}
                  >
                    <IconArrowUpRight size={13} color={color} stroke={2.4} />
                  </ThemeIcon>
                </Tooltip>
              )}
              <ThemeIcon
                size="lg"
                radius="md"
                variant="light"
                color={color}
                style={{
                  background: isLight ? `${color}15` : `${color}20`,
                  boxShadow: !isFlat && isHovered ? `inset 0 0 0 1px ${color}55` : 'none',
                  transition: reduceMotion ? 'none' : 'box-shadow 0.3s ease',
                }}
              >
                <Icon size={20} color={color} stroke={2} />
              </ThemeIcon>
            </Group>
          </Group>
          {/* centre the value block in the leftover space so tiles read balanced
              (neither crammed to the top nor to the bottom) at equal heights */}
          <Box id={valueId} style={{ flex: 1, display: 'flex', flexDirection: 'column', justifyContent: 'center' }}>{children}</Box>
        </Box>
      </Box>
    </Box>
  );
}
