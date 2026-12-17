import type { CSSProperties } from 'react';
import type { MantineThemeOverride } from '@mantine/core';
import { DISPLAY, FONT_SIZES, HEADING_SIZES, MONO, SANS, SPACING } from './type';

// Mantine theme of Vision, the effect-rich theme: colour hues, glass surfaces,
// rounder corners. Type and spacing are the shared ones (./type.ts), so the
// UI keeps its size across themes. The flat themes are built in ./index.ts.
// Hover and focus effects live in vision.css: Mantine applies these styles
// inline, so they cannot carry pseudo-classes.
// Floating surfaces (tooltips, menus, popovers) in the frosted glass of the
// cbftp menus and hint tooltips, instead of Mantine's light tooltip and slate
// dropdowns. Menu items hover in a faint indigo rather than the bright dark.4.
const GLASS_FLOAT = {
  backgroundColor: 'var(--glass)',
  border: '1px solid var(--glass-border)',
  backdropFilter: 'blur(14px) saturate(160%)',
  boxShadow: '0 14px 32px rgba(0, 0, 0, 0.32)',
} as const;

export const visionTheme: MantineThemeOverride = {
  primaryColor: 'brand',
  primaryShade: 5,
  defaultRadius: 'md',
  fontFamily: SANS,
  fontFamilyMonospace: MONO,
  colors: {
    brand: ['#e0e7ff', '#c7d2fe', '#a5b4fc', '#818cf8', '#6366f1', '#4f46e5', '#4338ca', '#3730a3', '#312e81', '#1e1b4b'],
    dark: ['#f8fafc', '#f1f5f9', '#e2e8f0', '#cbd5e1', '#94a3b8', '#64748b', '#475569', '#1e293b', '#0f172a', '#020617'],
    success: ['#ecfdf5', '#d1fae5', '#a7f3d0', '#6ee7b7', '#34d399', '#10b981', '#059669', '#047857', '#065f46', '#064e3b'],
    warning: ['#fffbeb', '#fef3c7', '#fde68a', '#fcd34d', '#fbbf24', '#f59e0b', '#d97706', '#b45309', '#92400e', '#78350f'],
    danger: ['#fef2f2', '#fee2e2', '#fecaca', '#fca5a5', '#f87171', '#ef4444', '#dc2626', '#b91c1c', '#991b1b', '#7f1d1d'],
  },
  headings: { fontFamily: DISPLAY, fontWeight: '700', sizes: HEADING_SIZES },
  fontSizes: FONT_SIZES,
  spacing: SPACING,
  radius: { xs: '4px', sm: '8px', md: '16px', lg: '24px', xl: '32px' },
  shadows: {
    xs: '0 2px 8px rgba(0, 0, 0, 0.2)',
    sm: '0 4px 12px rgba(0, 0, 0, 0.25)',
    md: '0 8px 32px rgba(0, 0, 0, 0.3)',
    lg: '0 16px 48px rgba(0, 0, 0, 0.35)',
    xl: '0 24px 64px rgba(0, 0, 0, 0.4)',
  },
  components: {
    Button: { defaultProps: { radius: 'md' }, styles: { root: { fontWeight: 600, transition: 'all 0.3s ease' } } },
    Card: {
      defaultProps: { radius: 'lg', padding: 'lg' },
      styles: {
        root: {
          background: 'linear-gradient(127.09deg, rgba(30, 41, 59, 0.9) 19.41%, rgba(40, 49, 71, 0.75) 76.65%)',
          backdropFilter: 'blur(20px)',
          border: '1px solid rgba(255, 255, 255, 0.1)',
          boxShadow: '0 8px 32px rgba(0, 0, 0, 0.3), 0 0 60px rgba(79, 70, 229, 0.1)',
          transition: 'all 0.3s ease',
        },
      },
    },
    Badge: { styles: { root: { fontWeight: 600, letterSpacing: '0.02em' } } },
    Tooltip: {
      styles: {
        tooltip: { ...GLASS_FLOAT, color: 'var(--text-primary)', backdropFilter: 'blur(10px)', boxShadow: '0 8px 24px rgba(0, 0, 0, 0.35)' },
      },
    },
    Menu: {
      styles: {
        dropdown: { ...GLASS_FLOAT, '--menu-item-hover': 'rgba(129, 140, 248, 0.14)' } as CSSProperties,
      },
    },
    Popover: { styles: { dropdown: GLASS_FLOAT } },
    Modal: {
      styles: {
        content: {
          background: 'linear-gradient(127.09deg, rgba(30, 41, 59, 0.98) 19.41%, rgba(40, 49, 71, 0.9) 76.65%)',
          backdropFilter: 'blur(30px)',
          border: '1px solid rgba(255, 255, 255, 0.12)',
        },
        header: { background: 'transparent', borderBottom: '1px solid rgba(255, 255, 255, 0.1)' },
      },
    },
    // Glass table: translucent head, uppercase labels.
    Table: {
      styles: {
        table: { borderCollapse: 'separate', borderSpacing: '0' },
        thead: { background: 'rgba(30, 41, 59, 0.8)' },
        th: { color: '#94a3b8', fontWeight: 600, fontSize: '0.7rem', textTransform: 'uppercase', letterSpacing: '0.05em', padding: '12px 16px' },
        td: { borderBottom: '1px solid rgba(255, 255, 255, 0.06)', padding: '12px 16px' },
        tr: { transition: 'background 0.2s ease' },
      },
    },
    NavLink: { styles: { root: { borderRadius: '12px', margin: '4px 0', transition: 'all 0.3s ease' } } },
    Input: {
      styles: {
        input: { background: 'rgba(30, 41, 59, 0.6)', border: '1px solid rgba(255, 255, 255, 0.1)', transition: 'all 0.3s ease' },
      },
    },
    Progress: { styles: { root: { background: 'rgba(255, 255, 255, 0.1)' }, section: { transition: 'width 0.5s ease' } } },
    Notifications: {
      styles: {
        notification: {
          background: 'linear-gradient(127.09deg, rgba(30, 41, 59, 0.98) 19.41%, rgba(40, 49, 71, 0.95) 76.65%)',
          backdropFilter: 'blur(20px)',
          border: '1px solid rgba(255, 255, 255, 0.12)',
          boxShadow: '0 8px 32px rgba(0, 0, 0, 0.4)',
        },
      },
    },
  },
};
