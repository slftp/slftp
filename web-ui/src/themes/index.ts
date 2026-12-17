import type { MantineColorsTuple, MantineThemeOverride } from '@mantine/core';
import { visionTheme } from './vision';
import { DISPLAY, FONT_SIZES, HEADING_SIZES, MONO, SANS, SPACING } from './type';

// Four themes, each bringing its colours and its effects:
//   Dark (default) and Light: monochrome and flat, the one inverse of the other.
//   Graphite: flat grey with colour: blue accent, tab and tile hues, status colours.
//   Vision: the effect-rich blue/purple look (./vision.ts, vision.css).
// The flat themes have one neutral ramp, three text roles and one accent;
// depth comes from surface steps and hairlines. Colour hues map onto the
// neutral ink, so only the status colours keep a hue (none in Dark/Light).

interface ThemePalette {
  dark: MantineColorsTuple;
  ink: MantineColorsTuple;
  accent: MantineColorsTuple;
  success: MantineColorsTuple;
  warning: MantineColorsTuple;
  danger: MantineColorsTuple;
  shadows: Record<'xs' | 'sm' | 'md' | 'lg' | 'xl', string>;
  primaryShade: { light: 5 | 6; dark: 5 | 6 };
  // Keep Mantine's colour hues (blue, cyan, violet, …) instead of mapping them
  // onto the neutral ink: Graphite shows tab, tile and chart colours.
  keepHues?: boolean;
  // Replaces Mantine's gray ramp (dimmed text, subtle gray buttons).
  gray?: MantineColorsTuple;
}

// --- Dark and Graphite ------------------------------------------------------
const ACCENT_DARK: MantineColorsTuple = ['#fff1f1', '#ffe0e1', '#ffc4c6', '#ffa3a7', '#ff8a8f', '#ff6369', '#f04f56', '#d93d44', '#b52d34', '#8a2026'];
const SUCCESS_DARK: MantineColorsTuple = ['#ecfdf5', '#d1fae5', '#a7f3d0', '#6ee7b7', '#4fcf9a', '#3fb984', '#2f9a6d', '#237a56', '#1a5c41', '#124230'];
const WARNING_DARK: MantineColorsTuple = ['#fdf8ec', '#f9edd0', '#f3dca5', '#ecc870', '#e6b655', '#e0a845', '#c98f33', '#a87329', '#835a22', '#5f401a'];
const INK_DARK: MantineColorsTuple = ['#f6f7f9', '#eef0f3', '#e2e5ea', '#d6dae0', '#c9cdd5', '#eceef2', '#d7dbe1', '#c2c7cf', '#9aa0ab', '#6b717c'];
const DARK_SHADOWS = {
  xs: '0 1px 2px rgba(0, 0, 0, 0.3)',
  sm: '0 2px 6px rgba(0, 0, 0, 0.3)',
  md: '0 6px 20px rgba(0, 0, 0, 0.3)',
  lg: '0 16px 40px rgba(0, 0, 0, 0.35)',
  xl: '0 24px 56px rgba(0, 0, 0, 0.4)',
};

const DARK_BASE: ThemePalette = {
  dark: ['#eceef2', '#dfe2e7', '#c9ced6', '#aeb4bf', '#9aa0ab', '#2a2d33', '#202227', '#17191c', '#131417', '#0f1012'],
  ink: INK_DARK,
  accent: ACCENT_DARK,
  success: SUCCESS_DARK,
  warning: WARNING_DARK,
  danger: ACCENT_DARK,
  shadows: DARK_SHADOWS,
  primaryShade: { light: 6, dark: 5 },
};

// Dark and Light are monochrome: every hue takes a grey ramp and brightness
// ranks them. On dark, danger is white (filled badges invert), warning light
// grey, success a calm mid grey; Light mirrors it towards black.
const NOIR_WARNING: MantineColorsTuple = ['#f6f7f9', '#eef0f3', '#e2e5ea', '#d6dae0', '#c9ced6', '#b4bac4', '#9aa0ab', '#858b96', '#6b717c', '#4a4f58'];
const NOIR_SUCCESS: MantineColorsTuple = ['#e2e5ea', '#c9ced6', '#aeb4bf', '#9aa0ab', '#8c929d', '#7c828d', '#6b717c', '#5b616c', '#4a4f58', '#3a3e46'];
const NOIR: ThemePalette = {
  ...DARK_BASE,
  accent: INK_DARK,
  success: NOIR_SUCCESS,
  warning: NOIR_WARNING,
  danger: INK_DARK,
};

// Graphite's accent (selection, switches, focus) is a calm blue: in red, a
// chosen option looked like a failed one, because errors are red too.
const ACCENT_GRAPHITE: MantineColorsTuple = ['#e7f5ff', '#d0ebff', '#a5d8ff', '#8ccafc', '#74c0fc', '#4dabf7', '#339af0', '#228be6', '#1c7ed6', '#1971c2'];

const GRAPHITE: ThemePalette = {
  ...DARK_BASE,
  accent: ACCENT_GRAPHITE,
  keepHues: true,
  dark: ['#f0f1f3', '#e3e5e9', '#cdd1d7', '#b2b7c0', '#9ca1ab', '#373a41', '#303238', '#26282d', '#212327', '#1d1f23'],
};

// --- Light ------------------------------------------------------------------
const ACCENT_LIGHT: MantineColorsTuple = ['#fff1f1', '#ffe0e1', '#ffc4c6', '#ffa3a7', '#ef6b71', '#e04d54', '#c2363b', '#a82c32', '#8f262b', '#6f1e22'];
const SUCCESS_LIGHT: MantineColorsTuple = ['#f0fdf4', '#dcfce7', '#bbf7d0', '#86efac', '#4ade80', '#22c55e', '#16a34a', '#15803d', '#166534', '#14532d'];
const WARNING_LIGHT: MantineColorsTuple = ['#fffbeb', '#fef3c7', '#fde68a', '#fcd34d', '#fbbf24', '#f59e0b', '#d97706', '#b45309', '#92400e', '#78350f'];
const DANGER_LIGHT: MantineColorsTuple = ['#fef2f2', '#fee2e2', '#fecaca', '#fca5a5', '#f87171', '#ef4444', '#dc2626', '#c2363b', '#991b1b', '#7f1d1d'];
const INK_LIGHT: MantineColorsTuple = ['#f3f4f6', '#e5e7ea', '#d0d4da', '#b4bac4', '#8e96a2', '#5b616c', '#17181b', '#111214', '#0c0d0f', '#070708'];
const LIGHT_SHADOWS = {
  xs: '0 1px 2px rgba(17, 18, 20, 0.06)',
  sm: '0 2px 6px rgba(17, 18, 20, 0.06)',
  md: '0 6px 16px rgba(17, 18, 20, 0.08)',
  lg: '0 12px 32px rgba(17, 18, 20, 0.10)',
  xl: '0 20px 48px rgba(17, 18, 20, 0.12)',
};

const LIGHT: ThemePalette = {
  // The same neutral ramp as the Light tokens (index.css): no blue cast.
  dark: ['#f6f7f9', '#eef0f3', '#e2e5ea', '#d0d4da', '#9aa0a8', '#6b7078', '#4a4f58', '#33363b', '#1d1f23', '#17181b'],
  ink: INK_LIGHT,
  accent: ACCENT_LIGHT,
  success: SUCCESS_LIGHT,
  warning: WARNING_LIGHT,
  danger: DANGER_LIGHT,
  shadows: LIGHT_SHADOWS,
  primaryShade: { light: 6, dark: 6 },
  // Mantine's shades 0-5 (borders, placeholders), darker 6-9: shade 6 drives
  // dimmed text and subtle gray buttons, which were 3.0-3.3:1 with #868e96.
  // #6b7078 gives 4.98:1 on white and 4.53:1 on the page.
  gray: ['#f8f9fa', '#f1f3f5', '#e9ecef', '#dee2e6', '#ced4da', '#adb5bd', '#6b7078', '#4a4f58', '#33363b', '#1d1f23'],
};

const NOIR_LIGHT_SUCCESS: MantineColorsTuple = ['#f3f4f6', '#e5e7ea', '#d0d4da', '#b4bac4', '#9aa0a8', '#80868f', '#6b7078', '#585d65', '#45494f', '#33363b'];
const NOIR_LIGHT_WARNING: MantineColorsTuple = ['#f3f4f6', '#e5e7ea', '#d0d4da', '#b4bac4', '#8e96a2', '#5b616c', '#3a3d44', '#2b2e34', '#1d1f23', '#111214'];
const NOIR_LIGHT: ThemePalette = {
  ...LIGHT,
  accent: INK_LIGHT,
  success: NOIR_LIGHT_SUCCESS,
  warning: NOIR_LIGHT_WARNING,
  danger: INK_LIGHT,
};

function buildTheme(p: ThemePalette): MantineThemeOverride {
  const neutralHues = p.keepHues ? {} : {
    blue: p.ink,
    cyan: p.ink,
    indigo: p.ink,
    violet: p.ink,
    purple: p.ink,
    grape: p.ink,
    pink: p.ink,
  };
  return {
    primaryColor: 'ink',
    primaryShade: p.primaryShade,
    autoContrast: true,
    defaultRadius: 'md',
    colors: {
      ...(p.gray ? { gray: p.gray } : {}),
      dark: p.dark,
      ink: p.ink,
      accent: p.accent,
      ...neutralHues,
      red: p.danger,
      green: p.success,
      teal: p.success,
      lime: p.success,
      yellow: p.warning,
      orange: p.warning,
    },
    fontFamily: SANS,
    fontFamilyMonospace: MONO,
    headings: {
      fontFamily: DISPLAY,
      fontWeight: '600',
      sizes: HEADING_SIZES,
    },
    fontSizes: FONT_SIZES,
    spacing: SPACING,
    radius: {
      xs: '4px',
      sm: '6px',
      md: '8px',
      lg: '14px',
      xl: '20px',
    },
    shadows: p.shadows,
    components: {
      Button: {
        defaultProps: {
          radius: 'md',
        },
        styles: {
          root: {
            fontWeight: 500,
          },
        },
      },
      Card: {
        defaultProps: {
          radius: 'lg',
          padding: 'lg',
        },
        styles: {
          root: {
            background: 'var(--bg-card)',
            border: '1px solid var(--border)',
            boxShadow: 'none',
          },
        },
      },
      Badge: {
        defaultProps: {
          radius: 'sm',
        },
        styles: {
          root: {
            fontWeight: 500,
            textTransform: 'none',
          },
        },
      },
      Modal: {
        styles: {
          content: {
            background: 'var(--bg-card)',
            border: '1px solid var(--border)',
          },
          header: {
            background: 'transparent',
            borderBottom: '1px solid var(--border)',
          },
        },
      },
      Menu: {
        styles: {
          dropdown: {
            background: 'var(--bg-card)',
            border: '1px solid var(--border)',
            boxShadow: 'var(--shadow)',
          },
        },
      },
      Tooltip: {
        styles: {
          tooltip: {
            background: 'var(--bg-card)',
            color: 'var(--text-primary)',
            border: '1px solid var(--border)',
            boxShadow: 'var(--shadow)',
          },
        },
      },
      Table: {
        styles: {
          thead: {
            background: 'transparent',
          },
          th: {
            color: 'var(--text-muted)',
            fontWeight: 500,
            fontSize: '0.75rem',
            textTransform: 'none',
            padding: '8px 12px',
            borderBottom: '1px solid var(--border)',
          },
          td: {
            borderBottom: '1px solid var(--border)',
            padding: '8px 12px',
          },
        },
      },
      NavLink: {
        styles: {
          root: {
            borderRadius: '8px',
          },
        },
      },
      Input: {
        styles: {
          input: {
            background: 'var(--bg-card-secondary)',
            border: '1px solid var(--border)',
          },
        },
      },
      Progress: {
        styles: {
          root: {
            background: 'var(--bg-hover)',
          },
        },
      },
    },
  };
}

export type ThemeType = 'dark' | 'minimal' | 'light' | 'vision';

// Stored keys (localStorage, body[data-theme]) keep upstream's names: Dark is
// Keep the stored Graphite preference compatible with the earlier Minimal theme.
export const THEMES = {
  dark: 'dark',
  light: 'light',
  graphite: 'minimal',
  vision: 'vision',
} as const satisfies Record<string, ThemeType>;

// Effect level, set by the theme: Vision is 'rich' (glass, glow, motion,
// vision.css), the others 'flat'. Mirrored as body[data-fx].
export type FxLevel = 'rich' | 'flat';

// Menu order. index.html applies the stored key before the first paint and
// repeats this list, the mono set and the effect rule: keep it in step with
// the three below.
export const THEME_ORDER: ThemeType[] = [THEMES.dark, THEMES.light, THEMES.graphite, THEMES.vision];

export function fxOf(theme: ThemeType): FxLevel {
  return theme === THEMES.vision ? 'rich' : 'flat';
}

// Dark and Light carry no hue (body[data-mono]).
export function isMonoTheme(theme: ThemeType): boolean {
  return theme === THEMES.dark || theme === THEMES.light;
}

export function isThemeType(value: unknown): value is ThemeType {
  return typeof value === 'string' && (THEME_ORDER as string[]).includes(value);
}

const mantineThemes: Record<ThemeType, MantineThemeOverride> = {
  [THEMES.dark]: buildTheme(NOIR),
  [THEMES.light]: buildTheme(NOIR_LIGHT),
  [THEMES.graphite]: buildTheme(GRAPHITE),
  [THEMES.vision]: visionTheme,
};

export function getMantineTheme(theme: ThemeType): MantineThemeOverride {
  return mantineThemes[theme];
}

export const themeLabels: Record<ThemeType, string> = {
  [THEMES.dark]: 'Dark',
  [THEMES.graphite]: 'Graphite',
  [THEMES.light]: 'Light',
  [THEMES.vision]: 'Vision',
};

// Page and accent colour of each theme, for the swatch in the theme menu.
export const themeSwatches: Record<ThemeType, [string, string]> = {
  [THEMES.dark]: ['#0f1012', '#eceef2'],
  [THEMES.light]: ['#ffffff', '#17181b'],
  [THEMES.graphite]: ['#26282d', '#4dabf7'],
  [THEMES.vision]: ['#0f1729', '#818cf8'],
};
