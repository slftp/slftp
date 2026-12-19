import { DISPLAY } from '../../themes/type';

// Numerals use tabular figures: digits keep a fixed width while values poll,
// without the terminal look of a monospace face. The large KPI figures
// (Dashboard tiles, StatTile, the clock) are set in the display face; their
// small companions ("/ 10", units) stay Inter. Technical strings (version,
// git hash, routes) and names stay monospace.
export const TABULAR_NUM = { fontVariantNumeric: 'tabular-nums' } as const;
export const DISPLAY_NUM = { fontFamily: DISPLAY, fontVariantNumeric: 'tabular-nums', letterSpacing: '-0.02em' } as const;
