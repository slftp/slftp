import type { AriaAttributes } from 'react';

export type AccessibleSortDirection = 'asc' | 'desc';

export function getAriaSort(
  active: boolean,
  direction: AccessibleSortDirection,
): AriaAttributes['aria-sort'] | undefined {
  if (!active) return undefined;
  return direction === 'asc' ? 'ascending' : 'descending';
}

export function getSortButtonLabel(
  label: string,
  active: boolean,
  direction: AccessibleSortDirection,
): string {
  if (!active) return `Sort by ${label}`;
  return `Sort by ${label}, currently ${direction === 'asc' ? 'ascending' : 'descending'}`;
}

export type SortDir = AccessibleSortDirection;
export type SortState = { key: string; dir: SortDir };
