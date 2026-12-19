import { addTransitionType, startTransition, type ViewTransitionProps } from 'react';
import { useReducedMotion } from '@mantine/hooks';
import { useIsFlat } from '../../context/ThemeContext';

/** Page transitions and rolling numbers: Vision only, and never with reduced motion. */
export function useFancyMotion(): boolean {
  const flat = useIsFlat();
  const reduced = useReducedMotion();
  return !flat && !reduced;
}

// A view-transition-name must be a plain CSS identifier; site and release
// names contain dots and other characters, so they become a short hash.
export function motionName(prefix: string, value: string): string {
  let hash = 0;
  for (let i = 0; i < value.length; i += 1) hash = (Math.imul(hash, 31) + value.charCodeAt(i)) | 0;
  return `${prefix}-${(hash >>> 0).toString(36)}`;
}

/** Transition type of changes inside one page (sorting, filtering a list). */
export const LOCAL_MOTION = 'cb-local';

// Runs a change inside a page (sort, filter) as a transition of its own type:
// list rows then move to their new place while the page as a whole stays put
// (the page boundary in Layout.tsx only animates router navigations).
export function localTransition(change: () => void) {
  startTransition(() => {
    addTransitionType(LOCAL_MOTION);
    change();
  });
}

/**
 * Props for a <Motion> around one row or card of a list: on a local change it
 * moves to its new place, joins or leaves; on any other transition it stays
 * still (no name, so it is not captured on its own).
 */
export function rowMotion(prefix: string, key: string) {
  return {
    name: motionName(prefix, key),
    default: 'none',
    update: { [LOCAL_MOTION]: 'cb-move', default: 'none' },
    enter: { [LOCAL_MOTION]: 'cb-row-in', default: 'none' },
    exit: { [LOCAL_MOTION]: 'cb-row-out', default: 'none' },
  } satisfies Omit<ViewTransitionProps, 'children'>;
}
