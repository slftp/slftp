import type { RouteEntry } from '../api/client';

export interface RouteChange {
  source: string;
  dest: string;
  after: RouteEntry | undefined;
  // When present, including undefined, require this state before writing.
  before?: RouteEntry;
}

export interface RouteIO {
  read: (source: string) => Promise<RouteEntry[]>;
  // `expected` is the route state the write is based on; the server must refuse
  // the write if the stored route differs at the moment of writing.
  write: (change: RouteChange, expected: RouteEntry | undefined) => Promise<void>;
}

export function routeExpectation(route: RouteEntry | undefined) {
  if (!route) return 'none';
  return [route.speed, route.locked, route.affil_only, route.no_affil].map((v) => (v === true ? 1 : v || 0)).join(',');
}

export function routeLabel({ source, dest }: RouteChange) {
  return `${source} → ${dest}`;
}

export function routeState(route: RouteEntry | undefined) {
  if (!route) return 'No route';
  const flags = [route.locked && 'Locked', route.affil_only && 'Affil Only', route.no_affil && 'No Affil'].filter(Boolean);
  return [`Speed ${route.speed}`, ...flags].join(', ');
}

function currentRoute(routes: RouteEntry[], dest: string) {
  return routes.find((route) => route.dest.toUpperCase() === dest.toUpperCase());
}

function sameRoute(a: RouteEntry | undefined, b: RouteEntry | undefined) {
  if (!a || !b) return a === b;
  return a.speed === b.speed && !!a.locked === !!b.locked
    && !!a.affil_only === !!b.affil_only && !!a.no_affil === !!b.no_affil;
}

export function canRestoreRoute(route: RouteEntry | undefined) {
  // The API interprets zero as deletion and refuses conflicting flags.
  return !route || (route.speed > 0 && route.speed <= 9 && !(route.affil_only && route.no_affil));
}

export function parseRouteEntry(value: unknown): RouteEntry {
  if (!value || typeof value !== 'object') throw new Error('Expected a route object');
  const { dest, speed, locked, affil_only, no_affil } = value as Partial<RouteEntry>;
  if (typeof dest !== 'string' || !dest.trim() || typeof speed !== 'number'
    || !Number.isInteger(speed) || speed < 0 || speed > 9) {
    throw new Error('Expected a destination and an integer speed from 0 to 9');
  }
  if ([locked, affil_only, no_affil].some((flag) => flag !== undefined && typeof flag !== 'boolean')) {
    throw new Error('Route flags must be true or false');
  }
  return { dest, speed, locked, affil_only, no_affil };
}

export function parseRouteImport(data: unknown, siteNames: string[]) {
  if (!data || typeof data !== 'object' || Array.isArray(data)) {
    throw new Error('Expected a JSON object mapping source sites to route lists');
  }
  const known = new Map(siteNames.map((name) => [name.toUpperCase(), name]));
  const changes = new Map<string, RouteChange>();
  for (const [name, entries] of Object.entries(data)) {
    if (!Array.isArray(entries)) throw new Error(`${name}: expected an array of routes`);
    if (entries.length === 0) continue;
    const source = known.get(name.toUpperCase());
    if (!source) throw new Error(`Unknown source site ${name}`);
    for (const entry of entries) {
      try {
        const route = parseRouteEntry(entry);
        const dest = known.get(route.dest.toUpperCase());
        if (!dest) throw new Error(`Unknown destination site ${route.dest}`);
        if (source === dest) throw new Error('Cannot create a route to the same site');
        if (route.affil_only && route.no_affil) throw new Error(`Conflicting affiliation flags for ${dest}`);
        const after = route.speed === 0 ? undefined : { ...route, dest };
        // Later entries win, as in the original sequential import.
        changes.set(JSON.stringify([source, dest]), { source, dest, after });
      } catch (error) {
        throw new Error(`${source}: ${error instanceof Error ? error.message : String(error)}`);
      }
    }
  }
  return [...changes.values()];
}

export async function previewRouteChanges(changes: RouteChange[], read: RouteIO['read']) {
  const routesBySource = new Map<string, RouteEntry[]>();
  const planned: RouteChange[] = [];
  for (const change of changes) {
    const { source, dest, after } = change;
    let routes = routesBySource.get(source);
    if (!routes) {
      routes = await read(source);
      routesBySource.set(source, routes);
    }
    const before = currentRoute(routes, dest);
    if (!sameRoute(before, after)) planned.push({ ...change, before });
  }
  return { planned, unchanged: changes.length - planned.length };
}

export async function runRouteChanges(changes: RouteChange[], io: RouteIO, stopOnFailure: boolean) {
  const undo: RouteChange[] = [];
  const unrestorable: string[] = [];
  const failures: { route: string; reason: string }[] = [];
  let confirmed = 0;
  let unchanged = 0;
  let attempted = 0;
  for (const change of changes) {
    attempted++;
    try {
      const current = currentRoute(await io.read(change.source), change.dest);
      if (sameRoute(current, change.after)) {
        unchanged++;
        continue;
      }
      if ('before' in change && !sameRoute(current, change.before)) {
        throw new Error('Route changed since it was recorded');
      }
      await io.write(change, current);
      confirmed++;
      if (canRestoreRoute(current)) {
        undo.unshift({ ...change, before: change.after, after: current });
      } else {
        unrestorable.push(routeLabel(change));
      }
    } catch (error) {
      failures.push({ route: routeLabel(change), reason: error instanceof Error ? error.message : String(error) });
      if (stopOnFailure) break;
    }
  }
  return { confirmed, unchanged, failures, undo, unrestorable, remaining: changes.length - attempted };
}
