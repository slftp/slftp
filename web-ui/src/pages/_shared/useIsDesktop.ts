import { useMediaQuery } from '@mantine/hooks';

const MANTINE_SM = '(min-width: 48em)';

// The app is client-rendered, so reading matchMedia for the initial value avoids
// mounting the wrong responsive tree for one frame before the effect runs.
export function useIsDesktop(): boolean {
  return useMediaQuery(MANTINE_SM, false, { getInitialValueInEffect: false });
}
