// Colours of the dashboard and statistics pages as CSS variables (values per theme in
// palette.css). They work anywhere a CSS colour does: style props, Mantine
// colour props, SVG attributes and color-mix(); never append hex alpha to them.
export const PALETTE = {
  ok: 'var(--cb-ok)',
  partial: 'var(--cb-partial)',
  warn: 'var(--cb-warn)',
  attention: 'var(--cb-attention)',
  bad: 'var(--cb-bad)',
  idle: 'var(--cb-idle)',
  okText: 'var(--cb-ok-text)',
  partialText: 'var(--cb-partial-text)',
  warnText: 'var(--cb-warn-text)',
  badText: 'var(--cb-bad-text)',
  up: 'var(--cb-up)',
  down: 'var(--cb-down)',
  volume: 'var(--cb-volume)',
  fast: 'var(--cb-fast)',
  medium: 'var(--cb-medium)',
  slow: 'var(--cb-slow)',
  ratioGood: 'var(--cb-ratio-good)',
  ratioEven: 'var(--cb-ratio-even)',
  ratioMid: 'var(--cb-ratio-mid)',
  ratioBad: 'var(--cb-ratio-bad)',
} as const;

export const SITE_PALETTE = Array.from({ length: 14 }, (_, i) => `var(--cb-site-${i + 1})`);

/** Translucent version of a palette colour (replaces hex alpha suffixes). */
export function tint(color: string, percent: number): string {
  return `color-mix(in srgb, ${color} ${percent}%, transparent)`;
}
