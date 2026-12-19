import { useState } from 'react';
import { Button, Checkbox, Group, Modal, SegmentedControl, Stack, Text } from '@mantine/core';
import { IconArrowNarrowRight, IconRoute } from '@tabler/icons-react';
import type { RouteEntry } from '../api/client';
import { canRestoreRoute, routeLabel, routeState, type RouteChange } from '../pages/routeChanges';
import './NativeRouteDialog.css';

const MODAL_STYLES = {
  content: {
    background: 'var(--gradient-card)',
    backdropFilter: 'blur(var(--fx-blur-lg))',
    border: '1px solid var(--glass-border)',
    boxShadow: 'var(--shadow-lg)',
  },
  header: { background: 'transparent', borderBottom: '1px solid var(--border)', paddingBottom: '16px' },
  body: { paddingTop: '20px' },
};

const SPEEDS = ['1', '2', '3', '4', '5', '6', '7', '8', '9'];

type Flag = 'locked' | 'affil_only' | 'no_affil';

const FLAGS: { key: Flag; title: string; text: string }[] = [
  { key: 'locked', title: 'Locked', text: 'Automatic speed changes leave this route alone.' },
  { key: 'affil_only', title: 'Affil only', text: 'Used for affiliated releases only.' },
  { key: 'no_affil', title: 'No affil', text: 'Never used for affiliated releases.' },
];

function Pill({ route }: { route: RouteEntry | undefined }) {
  return <span className="nr-pill" data-on={route ? true : undefined}><i />{route ? `Speed ${route.speed}` : 'No route'}</span>;
}

function Side({ source, dest, route }: { source: string; dest: string; route: RouteEntry | undefined }) {
  return (
    <div className="nr-side" data-on={route ? true : undefined}>
      <span className="nr-side-label">{source} → {dest}</span>
      <Text size="sm" fw="var(--fw-bold)">{route ? `${source} sends to ${dest}` : 'No configured route'}</Text>
      <span className="nr-side-text">{route ? routeState(route) : 'slFtp does not use this direction.'}</span>
    </div>
  );
}

const sameSettings = (a: RouteEntry | undefined, b: RouteEntry) => !!a && a.speed === b.speed
  && !!a.locked === !!b.locked && !!a.affil_only === !!b.affil_only && !!a.no_affil === !!b.no_affil;

export function NativeRouteDialog({ change, back, writing, onWrite, onClose }: {
  change: RouteChange;
  /** The opposite direction; left out when the routes of the destination are not loaded. */
  back?: { route: RouteEntry | undefined };
  writing: boolean;
  onWrite: (changes: RouteChange[], title: string) => void;
  onClose: () => void;
}) {
  const { before, source, dest } = change;
  const [speed, setSpeed] = useState(String(before?.speed || 5));
  const [flags, setFlags] = useState<Record<Flag, boolean>>({
    locked: !!before?.locked, affil_only: !!before?.affil_only, no_affil: !!before?.no_affil,
  });
  const [alsoBack, setAlsoBack] = useState(false);

  const toggle = (key: Flag) => setFlags((now) => {
    const next = { ...now, [key]: !now[key] };
    // The API refuses both affiliation flags at once.
    if (key === 'affil_only' && next.affil_only) next.no_affil = false;
    if (key === 'no_affil' && next.no_affil) next.affil_only = false;
    return next;
  });

  const after: RouteEntry = { dest, speed: Number(speed), ...flags };
  const backAfter: RouteEntry = { dest: source, speed: Number(speed), ...flags };
  const changes: RouteChange[] = [];
  if (!sameSettings(before, after)) changes.push({ ...change, after });
  if (alsoBack && back && !sameSettings(back.route, backAfter)) {
    changes.push({ source: dest, dest: source, before: back.route, after: backAfter });
  }
  const removals: RouteChange[] = [];
  if (before) removals.push({ ...change, after: undefined });
  if (alsoBack && back?.route) removals.push({ source: dest, dest: source, before: back.route, after: undefined });

  const write = (list: RouteChange[], title: string) => {
    onWrite(list, title);
    onClose();
  };

  return (
    <Modal
      opened onClose={onClose} size="lg" radius="lg" styles={MODAL_STYLES}
      title={(
        <Group gap="sm" wrap="nowrap">
          <IconRoute size={20} color="var(--primary-light)" aria-hidden="true" />
          <Text fw="var(--fw-bold)" size="md">Route {source} → {dest}</Text>
        </Group>
      )}
    >
      <Stack gap="md">
        <Group justify="flex-end"><Pill route={before} /></Group>
        <div className="nr-sides">
          <Side source={source} dest={dest} route={before} />
          <IconArrowNarrowRight size={22} className="nr-sides-arrow" aria-hidden="true" />
          {back
            ? <Side source={dest} dest={source} route={back.route} />
            : <div className="nr-side"><span className="nr-side-label">{dest} → {source}</span><span className="nr-side-text">Not loaded in this view.</span></div>}
        </div>

        <div>
          <Text size="sm" fw={500} mb={6}>Speed</Text>
          <SegmentedControl fullWidth value={speed} onChange={setSpeed} data={SPEEDS} aria-label="Speed" />
        </div>

        <div>
          <Text size="sm" fw={500} mb={6}>Options</Text>
          <div className="nr-choice">
            {FLAGS.map((flag) => (
              <button
                key={flag.key} type="button" role="checkbox" aria-checked={flags[flag.key]}
                className="nr-choice-item" onClick={() => toggle(flag.key)}
              >
                <b>{flag.title}</b>
                <span>{flag.text}</span>
              </button>
            ))}
          </div>
        </div>

        {back && (
          <Checkbox
            checked={alsoBack} onChange={(event) => setAlsoBack(event.currentTarget.checked)}
            label={`Also the way back (${dest} → ${source})`}
            description={<>Currently: <Pill route={back.route} /></>}
          />
        )}

        <div className="nr-preview">
          {changes.length
            ? changes.map((item) => <span key={routeLabel(item)}><b>{routeLabel(item)}</b>: {routeState(item.before)} → {routeState(item.after)}</span>)
            : <span>Nothing changes: the route already has these settings.</span>}
        </div>
        {!canRestoreRoute(before) && <Text size="xs" c="dimmed">The API cannot restore this route’s current settings after a change.</Text>}

        <Group justify="space-between">
          {removals.length > 0 && (
            <Button variant="light" color="red" disabled={writing} onClick={() => write(removals, removals.length > 1 ? 'Routes deleted' : 'Route deleted')}>
              {removals.length > 1 ? 'Delete both directions' : 'Delete route'}
            </Button>
          )}
          <Group ml="auto">
            <Button variant="subtle" color="gray" onClick={onClose}>Cancel</Button>
            <Button
              disabled={writing || !changes.length} onClick={() => write(changes, before ? 'Route updated' : 'Route created')}
              style={changes.length ? { background: 'var(--primary-gradient)', border: 0, color: 'var(--on-primary)' } : undefined}
            >
              {!changes.length ? 'Already set' : before ? 'Save route' : 'Create route'}
            </Button>
          </Group>
        </Group>
      </Stack>
    </Modal>
  );
}
