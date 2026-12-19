/* eslint-disable react-refresh/only-export-components -- a context module: the
   provider ships with its hooks, as React's own context pattern does. */
import { createContext, useContext, useState, useEffect, useCallback, useMemo, type ReactNode } from 'react';
import { flushSync } from 'react-dom';
import type { MantineThemeOverride } from '@mantine/core';
import { THEME_ORDER, THEMES, getMantineTheme, isMonoTheme, isThemeType, fxOf, themeLabels, themeSwatches, type FxLevel, type ThemeType } from '../themes';
import { useIdleFlag } from '../utils/useIdleFlag';

export type { FxLevel, ThemeType };

// One choice: the theme. It brings its colours and its effects. Vision (default)
// is the effect-rich look, Dark and Light are monochrome and flat, Graphite is
// flat with colour. The effect level ('flat', or 'rich' for Vision)
// follows the theme and is mirrored as body[data-fx] for the CSS.
// Density scales the whole UI via the root font-size (see index.css), so fonts,
// paddings, icons and cards grow/shrink together.
export type DensityType = 'sm' | 'md' | 'lg';

const DENSITY_LABELS: Record<DensityType, string> = {
  sm: 'Small',
  md: 'Medium',
  lg: 'Large',
};

/** Screen point a theme change starts from (Vision reveals itself from there). */
export interface ThemeChangeOrigin {
  x: number;
  y: number;
}

interface ThemeContextValue {
  currentTheme: ThemeType;
  theme: MantineThemeOverride;
  setTheme: (theme: ThemeType, origin?: ThemeChangeOrigin) => void;
  toggleTheme: () => void;
  themeLabel: string;
  availableThemes: { value: ThemeType; label: string; swatch: [string, string] }[];
  currentFx: FxLevel;
  currentDensity: DensityType;
  setDensity: (density: DensityType) => void;
  densityLabel: string;
  availableDensities: { value: DensityType; label: string }[];
}

const STORAGE_KEY = 'slftp-webui-theme-v2';
// Written on every visit while Dark was the default, so a stored 'dark' there
// is no choice of the user's.
const LEGACY_THEME_STORAGE_KEY = 'slftp-webui-theme';
// Former style switch; the theme decides now, so both keys are cleared.
const OLD_STYLE_STORAGE_KEYS = ['slftp-webui-style', 'slftp-webui-style-v2'];
const DENSITY_STORAGE_KEY = 'slftp-webui-density';
const LEGACY_SIZE_STORAGE_KEY = 'slftp-webui-size';

const ThemeContext = createContext<ThemeContextValue | undefined>(undefined);

interface ThemeProviderProps {
  children: ReactNode;
  defaultTheme?: ThemeType;
  defaultDensity?: DensityType;
}

const isDensityType = (value: unknown): value is DensityType => value === 'sm' || value === 'md' || value === 'lg';

function readStored<T>(key: string, isValid: (value: unknown) => value is T, fallback: T): T {
  if (typeof window === 'undefined') return fallback;
  try {
    const stored = localStorage.getItem(key);
    return isValid(stored) ? stored : fallback;
  } catch {
    return fallback;
  }
}

// The data attributes the CSS keys on: body[data-theme], body[data-fx]
// (effect level) and body[data-mono] (Dark and Light: the colour tokens turn
// grey). index.html sets the same before the first paint.
function applyThemeAttributes(theme: ThemeType) {
  document.body.setAttribute('data-theme', theme);
  document.body.setAttribute('data-fx', fxOf(theme));
  document.body.toggleAttribute('data-mono', isMonoTheme(theme));
}

type StartViewTransition = (update: () => void) => { finished: Promise<void> };

// A theme change runs as a View Transition where the browser has them and the
// user allows motion: every theme opens the same way, as a circle from the
// menu item (index.css, html[data-theme-switch]). Otherwise the change is
// instant. Page content stays where it is: entrance animations keep their
// names in every theme, so a new theme never plays them again.
function themeTransition(origin: ThemeChangeOrigin | undefined, update: () => void) {
  const start = (document as Document & { startViewTransition?: StartViewTransition }).startViewTransition;
  if (!start || window.matchMedia('(prefers-reduced-motion: reduce)').matches) {
    update();
    return;
  }
  const root = document.documentElement;
  const x = origin?.x ?? window.innerWidth - 40;
  const y = origin?.y ?? 24;
  root.style.setProperty('--vt-x', `${x}px`);
  root.style.setProperty('--vt-y', `${y}px`);
  root.style.setProperty('--vt-r', `${Math.hypot(Math.max(x, window.innerWidth - x), Math.max(y, window.innerHeight - y))}px`);
  root.dataset.themeSwitch = 'reveal';
  start.call(document, update).finished.finally(() => {
    delete root.dataset.themeSwitch;
  });
}

export function ThemeProvider({ children, defaultTheme = THEMES.vision, defaultDensity = 'md' }: ThemeProviderProps) {
  const [currentTheme, setCurrentTheme] = useState<ThemeType>(() => {
    const legacy = readStored(LEGACY_THEME_STORAGE_KEY, isThemeType, defaultTheme);
    return readStored(STORAGE_KEY, isThemeType, legacy === THEMES.dark ? defaultTheme : legacy);
  });
  const currentFx = fxOf(currentTheme);
  const [currentDensity, setCurrentDensity] = useState<DensityType>(() => {
    const legacy = readStored(LEGACY_SIZE_STORAGE_KEY, (value): value is 'small' | 'large' =>
      value === 'small' || value === 'large', undefined);
    return readStored(DENSITY_STORAGE_KEY, isDensityType, legacy === 'small' ? 'sm' : legacy === 'large' ? 'lg' : defaultDensity);
  });
  // Ambient loops rest while nobody uses the page (body[data-idle]).
  useIdleFlag();

  // Persist the choices and mirror them onto data attributes for the CSS
  // (applyThemeAttributes) and html[data-density] (the density rule overrides
  // the root font-size, so every rem-based size follows).
  useEffect(() => {
    try {
      localStorage.setItem(STORAGE_KEY, currentTheme);
      OLD_STYLE_STORAGE_KEYS.forEach((key) => localStorage.removeItem(key));
    } catch {
      // storage unavailable: the choice lasts for this visit only
    }
    applyThemeAttributes(currentTheme);
  }, [currentTheme]);

  useEffect(() => {
    try {
      localStorage.setItem(DENSITY_STORAGE_KEY, currentDensity);
    } catch {
      // storage unavailable: the choice lasts for this visit only
    }
    document.documentElement.setAttribute('data-density', currentDensity);
  }, [currentDensity]);

  // The new theme has to be in the DOM when the transition's callback returns,
  // so the attributes are set right there and React renders synchronously.
  const setTheme = useCallback((theme: ThemeType, origin?: ThemeChangeOrigin) => {
    if (!isThemeType(theme) || theme === currentTheme) return;
    themeTransition(origin, () => {
      applyThemeAttributes(theme);
      flushSync(() => setCurrentTheme(theme));
    });
  }, [currentTheme]);

  const setDensity = useCallback((density: DensityType) => {
    if (isDensityType(density)) setCurrentDensity(density);
  }, []);

  const toggleTheme = useCallback(() => {
    setCurrentTheme((prev) => THEME_ORDER[(THEME_ORDER.indexOf(prev) + 1) % THEME_ORDER.length]);
  }, []);

  const theme = useMemo(() => getMantineTheme(currentTheme), [currentTheme]);

  const value: ThemeContextValue = {
    currentTheme,
    theme,
    setTheme,
    toggleTheme,
    themeLabel: themeLabels[currentTheme],
    availableThemes: THEME_ORDER.map((key) => ({ value: key, label: themeLabels[key], swatch: themeSwatches[key] })),
    currentFx,
    currentDensity,
    setDensity,
    densityLabel: DENSITY_LABELS[currentDensity],
    availableDensities: (['sm', 'md', 'lg'] as DensityType[]).map((key) => ({ value: key, label: DENSITY_LABELS[key] })),
  };

  return (
    <ThemeContext.Provider value={value}>
      {children}
    </ThemeContext.Provider>
  );
}

export function useTheme() {
  const context = useContext(ThemeContext);
  if (context === undefined) {
    throw new Error('useTheme must be used within a ThemeProvider');
  }
  return context;
}

// Hook for components that want to handle theme gracefully if outside provider
export function useThemeSafe(): ThemeContextValue | null {
  return useContext(ThemeContext) ?? null;
}

// True for the monochrome themes (Dark, Light): decorative colour (tab, tile,
// chip and chart hues) turns neutral. Falls back to the default theme (Vision).
export function useIsMono(): boolean {
  return isMonoTheme(useContext(ThemeContext)?.currentTheme ?? THEMES.vision);
}

// Convenience: true for the flat themes (all but Vision). Used by the heavy
// pages to drop inline + imperative effects (glow/blur). Falls back to false
// (the default theme is Vision) if used outside a provider.
export function useIsFlat(): boolean {
  return (useContext(ThemeContext)?.currentFx ?? 'rich') === 'flat';
}
