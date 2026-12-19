/* eslint-disable react-refresh/only-export-components -- app entry point: nothing imports
   this module, so its local root components are no Fast Refresh boundary to preserve. */
import { StrictMode, useMemo } from 'react';
import { createRoot } from 'react-dom/client';
import { MantineProvider, createTheme } from '@mantine/core';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { Notifications } from '@mantine/notifications';
import App from './App.tsx';
import { ThemeProvider, useTheme } from './context/ThemeContext';
import { THEMES } from './themes';
import '@mantine/core/styles.css';
import '@mantine/notifications/styles.css';
// Bundled ligature mono for the rules editor (self-contained, no per-user font
// install needed). Regular + bold cover the editor's normal/bold token styles.
import '@fontsource/jetbrains-mono/400.css';
import '@fontsource/jetbrains-mono/700.css';
// Bundled UI font: the themes already name 'Inter' first, so every device renders
// the intended face instead of a system fallback. Weights match the UI's fw values.
import '@fontsource/inter/400.css';
import '@fontsource/inter/500.css';
import '@fontsource/inter/600.css';
import '@fontsource/inter/700.css';
import '@fontsource/inter/800.css';
// Display face for titles and large figures (themes/type.ts DISPLAY).
import '@fontsource-variable/manrope';
import './index.css';
// Vision's effect layer comes after the flat base so its rules win at equal specificity.
import './vision.css';

const queryClient = new QueryClient({
  defaultOptions: {
    queries: {
      refetchOnWindowFocus: false,
      retry: 2,
      staleTime: 30000,
    },
  },
});

// Flat notifications; Vision brings its own (themes/vision.ts).
const notificationStyles = {
  notification: {
    background: 'var(--bg-card)',
    border: '1px solid var(--border)',
    boxShadow: 'var(--shadow)',
    color: 'var(--text-primary)',
  },
};

// Inner component that has access to theme context
function ThemedApp() {
  const { currentTheme, currentFx, theme } = useTheme();
  const mantineTheme = useMemo(() => createTheme(theme), [theme]);
  const colorScheme = currentTheme === 'light' ? 'light' : 'dark';

  return (
    <MantineProvider theme={mantineTheme} forceColorScheme={colorScheme}>
      <Notifications
        position="top-right"
        styles={currentFx === 'flat' ? notificationStyles : undefined}
      />
      <QueryClientProvider client={queryClient}>
        <App />
      </QueryClientProvider>
    </MantineProvider>
  );
}

// Root component with providers
function Root() {
  return (
    <StrictMode>
      <ThemeProvider defaultTheme={THEMES.vision}>
        <ThemedApp />
      </ThemeProvider>
    </StrictMode>
  );
}

createRoot(document.getElementById('root')!).render(<Root />);
