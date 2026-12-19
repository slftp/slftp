// Shared tooltip styling + speed-explanation copy, used by the Races and
// Statistics pages. Kept in a constants-only module so the JSX SpeedInfo component
// can live in its own .tsx (react-refresh: a file may only export components).

// Glassmorphism tooltip styling so the popover blends with the UI (not white).
export const GLASS_TOOLTIP_STYLES = {
  tooltip: {
    background: 'var(--glass)',
    border: '1px solid var(--glass-border)',
    backdropFilter: 'blur(10px)',
    color: 'var(--mantine-color-text)',
    boxShadow: '0 8px 24px rgba(0,0,0,0.35)',
  },
} as const;

// Explains the aggregated avg-speed figure + its outlier handling.
export const SPEED_HINT = 'Average file transfer speed — tiny files (< 1 MB) are skipped and the slowest/fastest 5 % dropped, so the number stays realistic.';

// Enables tap-to-open on touch devices for purely informational tooltips (badges/info
// dots with no click action of their own) — Mantine's default is hover-only, which
// leaves mobile users with no way to reach the hint at all.
export const INFO_TOOLTIP_EVENTS = { hover: true, focus: false, touch: true } as const;

// Explanatory hover hint inside a tile that is itself the keyboard target: mouse
// only, so it adds no nested tab stop (the dashboard's peak and site-count hints).
export const HINT_TOOLTIP = {
  withArrow: true,
  openDelay: 250,
  styles: GLASS_TOOLTIP_STYLES,
  events: { hover: true, focus: false, touch: false },
} as const;
