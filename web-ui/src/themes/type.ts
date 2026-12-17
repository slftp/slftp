// Type and spacing shared by every theme, so switching themes never changes
// the size of the UI. Inter is bundled (main.tsx), so each device renders the
// same face; the system faces are only a fallback while it loads.
export const SANS = "'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', 'Helvetica Neue', Arial, sans-serif";
export const MONO = "'JetBrains Mono', 'Fira Code', 'Monaco', monospace";
// Titles and large figures: Manrope, calmer and more open than Inter at size
// (Inter reads as the default face of every generated dashboard). Body text,
// labels and small figures stay Inter.
export const DISPLAY = `'Manrope Variable', ${SANS}`;

export const HEADING_SIZES = {
  h1: { fontSize: '1.75rem', lineHeight: '1.2' },
  h2: { fontSize: '1.5rem', lineHeight: '1.25' },
  h3: { fontSize: '1.25rem', lineHeight: '1.3' },
  h4: { fontSize: '1.125rem', lineHeight: '1.35' },
  h5: { fontSize: '1rem', lineHeight: '1.4' },
  h6: { fontSize: '0.875rem', lineHeight: '1.4' },
};

export const FONT_SIZES = { xs: '0.75rem', sm: '0.8125rem', md: '0.875rem', lg: '1rem', xl: '1.25rem' };

export const SPACING = { xs: '0.5rem', sm: '0.75rem', md: '1rem', lg: '1.25rem', xl: '1.5rem' };
