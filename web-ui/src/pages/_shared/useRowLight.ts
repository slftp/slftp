import type { FocusEvent, PointerEvent } from 'react';
import { useReducedMotion } from '@mantine/hooks';
import { useIsFlat } from '../../context/ThemeContext';

// Pointer-following light for table rows (Vision). The handlers only write
// paint-only CSS variables onto the row and its cells, so moving the pointer never
// re-renders the table. The matching CSS lives with the page that uses it.
export function useRowLight() {
  const isFlat = useIsFlat();
  const reduceMotion = useReducedMotion();

  const update = (row: HTMLTableRowElement, clientX?: number, refreshOffsets = false) => {
    if (isFlat || reduceMotion) return;
    const bounds = row.getBoundingClientRect();
    const width = String(bounds.width);
    const position = clientX === undefined
      ? row.cells[0].getBoundingClientRect().width / 2
      : clientX - bounds.left;
    if (refreshOffsets || row.style.getPropertyValue('--stats-focus-width') !== width) {
      // Read all offsets before writing, including after a viewport/density change.
      const offsets = Array.from(row.cells, (cell) => cell.getBoundingClientRect().left - bounds.left);
      offsets.forEach((offset, index) => row.cells[index].style.setProperty('--stats-cell-offset', `${offset}px`));
      row.style.setProperty('--stats-focus-width', width);
    }
    row.style.setProperty('--stats-focus-x', `${position}px`);
  };

  const onPointer = (event: PointerEvent<HTMLTableRowElement>) => {
    if (event.pointerType === 'mouse') update(event.currentTarget, event.clientX, event.type === 'pointerenter');
  };
  const onFocus = (event: FocusEvent<HTMLTableRowElement>) => update(event.currentTarget, undefined, true);

  return { onPointerEnter: onPointer, onPointerMove: onPointer, onFocus };
}
