import { Badge, Group, Stack, Text, TextInput } from '@mantine/core';
import { IconLock, IconSearch } from '@tabler/icons-react';
import { useLayoutEffect, useMemo, useRef, useState, type KeyboardEvent } from 'react';
import type { RouteEntry } from '../api/client';
import './NativeRouteGrid.css';

interface NativeRouteGridProps {
  siteNames: string[];
  routes: ReadonlyMap<string, RouteEntry[]>;
  unavailableSources?: ReadonlySet<string>;
  disabled?: boolean;
  onSelect: (source: string, dest: string, route: RouteEntry | undefined) => void;
}

// Cells grow with the free space: as wide as the card allows and low enough that
// the whole matrix fits the window. Below CELL_MIN it scrolls instead.
const CELL_MIN = 18;
const CELL_MAX = 56;
const GAP = 3.2;
// Info line and page padding under the matrix.
const BELOW = 72;

const arrowSteps: Record<string, [number, number]> = {
  ArrowUp: [-1, 0],
  ArrowDown: [1, 0],
  ArrowLeft: [0, -1],
  ArrowRight: [0, 1],
};

function describeRoute(source: string, dest: string, route?: RouteEntry) {
  const name = `${source} → ${dest}`;
  if (!route) return `${name} · No configured route`;
  return [
    name,
    `Speed ${route.speed}`,
    route.locked && 'Locked',
    route.affil_only && 'Affil only',
    route.no_affil && 'No affil',
  ].filter(Boolean).join(' · ');
}

export function NativeRouteGrid({ siteNames, routes, unavailableSources, disabled, onSelect }: NativeRouteGridProps) {
  const [sourceFilter, setSourceFilter] = useState('');
  const [destFilter, setDestFilter] = useState('');
  const [focusedRoute, setFocusedRoute] = useState<{ source: string; dest: string } | null>(null);
  const infoRef = useRef<HTMLParagraphElement>(null);
  const tableRef = useRef<HTMLTableElement>(null);
  const highlighted = useRef<HTMLElement[]>([]);

  const names = useMemo(() => [...siteNames].sort((a, b) => a.localeCompare(b)), [siteNames]);
  const sources = names.filter(name => name.toLowerCase().includes(sourceFilter.trim().toLowerCase()));
  const destinations = names.filter(name => name.toLowerCase().includes(destFilter.trim().toLowerCase()));
  const bySource = useMemo(() => new Map(Array.from(routes, ([source, entries]) =>
    [source, new Map(entries.map(route => [route.dest.toUpperCase(), route]))]
  )), [routes]);

  const hasFocusedRoute = focusedRoute && sources.includes(focusedRoute.source)
    && destinations.includes(focusedRoute.dest) && !unavailableSources?.has(focusedRoute.source);
  const firstSource = sources.findIndex(name =>
    !unavailableSources?.has(name) && destinations.some(dest => dest !== name));
  const firstDest = destinations.findIndex(name => name !== sources[firstSource]);

  const scrollRef = useRef<HTMLDivElement>(null);
  const rowCount = sources.length;
  const colCount = destinations.length;

  useLayoutEffect(() => {
    const wrap = scrollRef.current;
    const table = tableRef.current;
    if (!wrap || !table || !rowCount || !colCount) return;
    const fit = () => {
      const rowHead = table.tBodies[0]?.querySelector<HTMLElement>('th')?.offsetWidth ?? 0;
      const outCol = table.tHead?.querySelector<HTMLElement>('th:last-child')?.offsetWidth ?? 0;
      const head = table.tHead?.offsetHeight ?? 0;
      const foot = table.tFoot?.offsetHeight ?? 0;
      const byWidth = (wrap.clientWidth - rowHead - outCol - GAP * (colCount + 3) - 8) / colCount;
      const top = wrap.getBoundingClientRect().top + window.scrollY;
      const byHeight = (window.innerHeight - top - BELOW - head - foot - GAP * (rowCount + 3) - 10) / rowCount;
      const size = Math.max(CELL_MIN, Math.min(CELL_MAX, Math.floor(Math.min(byWidth, byHeight))));
      table.style.setProperty('--cell-size', `${size}px`);
      table.dataset.size = size < 28 ? 'sm' : 'lg';
    };
    fit();
    const observer = new ResizeObserver(fit);
    observer.observe(wrap);
    window.addEventListener('resize', fit);
    return () => { observer.disconnect(); window.removeEventListener('resize', fit); };
  }, [rowCount, colCount]);

  function highlight(button?: HTMLButtonElement) {
    for (const element of highlighted.current) element.removeAttribute('data-highlight');
    highlighted.current = [];
    if (!button) {
      if (infoRef.current) infoRef.current.textContent = 'Select a cell to inspect or edit its route.';
      return;
    }
    const row = tableRef.current?.querySelector<HTMLElement>(`[data-source-row="${button.dataset.row}"]`);
    const col = tableRef.current?.querySelector<HTMLElement>(`[data-dest-col="${button.dataset.col}"]`);
    for (const heading of [row, col]) {
      if (heading) {
        heading.dataset.highlight = '';
        highlighted.current.push(heading);
      }
    }
    if (infoRef.current) infoRef.current.textContent = button.getAttribute('aria-label');
  }

  function moveFocus(event: KeyboardEvent<HTMLTableElement>) {
    const step = arrowSteps[event.key];
    const current = (event.target as HTMLElement).closest<HTMLButtonElement>('button[data-row]');
    if (!step || !current) return;
    event.preventDefault();

    let row = Number(current.dataset.row) + step[0];
    let col = Number(current.dataset.col) + step[1];
    while (row >= 0 && row < sources.length && col >= 0 && col < destinations.length) {
      const next = tableRef.current?.querySelector<HTMLButtonElement>(`button[data-row="${row}"][data-col="${col}"]`);
      if (next) {
        next.focus();
        return;
      }
      row += step[0];
      col += step[1];
    }
  }

  return (
    <Stack gap="xs">
      <Group gap="sm">
        <TextInput size="xs" aria-label="Filter source sites" placeholder="From site" value={sourceFilter}
          leftSection={<IconSearch size="0.9rem" />} onChange={event => {
            setFocusedRoute(null);
            highlight();
            setSourceFilter(event.currentTarget.value);
          }} />
        <TextInput size="xs" aria-label="Filter destination sites" placeholder="To site" value={destFilter}
          leftSection={<IconSearch size="0.9rem" />} onChange={event => {
            setFocusedRoute(null);
            highlight();
            setDestFilter(event.currentTarget.value);
          }} />
        <Group gap={6} aria-label="Route matrix legend">
          <Badge variant="light" color="teal" size="sm">Speed 8–9</Badge>
          <Badge variant="light" color="blue" size="sm">5–7</Badge>
          <Badge variant="light" color="yellow" size="sm">3–4</Badge>
          <Badge variant="light" color="red" size="sm">1–2</Badge>
          <Text size="xs" c="dimmed">– no route · ? unavailable · A affil only · N no affil · <IconLock size="0.8rem" /> locked</Text>
        </Group>
      </Group>
      {sources.length && destinations.length ? (
        <div className="native-route-scroll" ref={scrollRef}>
          <table
            ref={tableRef}
            className="native-route-grid"
            aria-label="Route matrix, sources in rows and destinations in columns"
            onKeyDown={moveFocus}
            onPointerOver={event => {
              const button = (event.target as HTMLElement).closest<HTMLButtonElement>('button[data-row]');
              if (button) highlight(button);
            }}
            onPointerLeave={() => highlight(
              tableRef.current?.querySelector<HTMLButtonElement>('button[data-row]:focus') ?? undefined
            )}
            onFocus={event => {
              const { target } = event;
              if (!(target instanceof HTMLButtonElement)) return;
              const { source, dest } = target.dataset;
              if (!source || !dest) return;
              if (focusedRoute?.source !== source || focusedRoute.dest !== dest) setFocusedRoute({ source, dest });
              highlight(target);
            }}
            onBlur={event => {
              if (!event.currentTarget.contains(event.relatedTarget)) highlight();
            }}
          >
            <thead>
              <tr>
                <th scope="col" className="native-route-corner">From ↓ · To →</th>
                {destinations.map((dest, col) => (
                  <th scope="col" key={dest} data-dest-col={col} title={dest}>
                    <span className="native-route-col-name">{dest}</span>
                  </th>
                ))}
                <th scope="col" title="Configured routes to displayed destinations">Out</th>
              </tr>
            </thead>
            <tbody>
              {sources.map((source, row) => {
                const unavailable = unavailableSources?.has(source);
                const outgoing = bySource.get(source);
                const count = destinations.filter(dest => dest !== source && outgoing?.has(dest.toUpperCase())).length;
                return (
                  <tr key={source}>
                    <th scope="row" data-source-row={row} title={source}><span>{source}</span></th>
                    {destinations.map((dest, col) => {
                      if (source === dest) {
                        return <td key={dest}><span className="native-route-cell native-route-self" aria-label="Same site" /></td>;
                      }
                      if (unavailable) {
                        return <td key={dest}><span className="native-route-cell" title="Routes unavailable">?</span></td>;
                      }
                      const route = outgoing?.get(dest.toUpperCase());
                      const speed = route?.speed ?? 0;
                      const tier = speed >= 8 ? 'high' : speed >= 5 ? 'medium' : speed >= 3 ? 'low' : speed > 0 ? 'slow' : 'empty';
                      return (
                        <td key={dest}>
                          <button
                            type="button"
                            className="native-route-cell"
                            tabIndex={(hasFocusedRoute
                              ? focusedRoute.source === source && focusedRoute.dest === dest
                              : row === firstSource && col === firstDest) ? 0 : -1}
                            data-row={row}
                            data-col={col}
                            data-source={source}
                            data-dest={dest}
                            data-tier={tier}
                            aria-label={describeRoute(source, dest, route)}
                            aria-disabled={disabled || undefined}
                            onClick={() => { if (!disabled) onSelect(source, dest, route); }}
                          >
                            {route?.speed ?? '–'}
                            {(route?.locked || route?.affil_only || route?.no_affil) && (
                              <span className="native-route-flags" aria-hidden="true">
                                {route.locked && <IconLock size="0.55rem" />}
                                {route.affil_only && 'A'}
                                {route.no_affil && 'N'}
                              </span>
                            )}
                          </button>
                        </td>
                      );
                    })}
                    <td className="native-route-count">{unavailable ? '?' : count}</td>
                  </tr>
                );
              })}
            </tbody>
            <tfoot>
              <tr>
                <th scope="row" title="Configured routes from displayed sources">In</th>
                {destinations.map(dest => {
                  const count = sources.filter(source => source !== dest && !unavailableSources?.has(source)
                    && bySource.get(source)?.has(dest.toUpperCase())).length;
                  const partial = sources.some(source => source !== dest && unavailableSources?.has(source));
                  return <td className="native-route-count" key={dest} title={partial ? 'Some source routes are unavailable' : undefined}>
                    {count}{partial ? '+' : ''}
                  </td>;
                })}
                <td />
              </tr>
            </tfoot>
          </table>
        </div>
      ) : <Text size="sm" c="dimmed">No sites match these filters.</Text>}
      <Text component="p" size="sm" c="dimmed" ref={infoRef}>Select a cell to inspect or edit its route.</Text>
    </Stack>
  );
}
