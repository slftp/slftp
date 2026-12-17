import { PageHeader } from '../components/PageHeader';
import { Card, Stack, Group, Text, NumberInput, Button, Checkbox, ScrollArea, Badge, Table, Loader, Center, MultiSelect, SegmentedControl, Tooltip, Modal, ActionIcon, TextInput, CloseButton, Paper, FileButton, Alert } from '@mantine/core';
import { IconRefresh, IconGridDots, IconBolt, IconEdit, IconSearch, IconDownload, IconUpload } from '@tabler/icons-react';
import { useQuery, useMutation, useQueryClient, useIsMutating } from '@tanstack/react-query';
import { useMemo, useRef, useState } from 'react';
import { apiClient } from '../api/client';
import type { Site, RouteEntry } from '../api/client';
import { notifications } from '@mantine/notifications';
import { NativeRouteGrid } from '../components/NativeRouteGrid';

import { canRestoreRoute, parseRouteEntry, parseRouteImport, previewRouteChanges, routeExpectation, routeLabel, routeState, runRouteChanges, type RouteChange } from './routeChanges';

const ROUTE_WRITE_KEY = ['native-route-write'];
let nextRouteNotification = 0;

async function getSiteRoutes(source: string): Promise<RouteEntry[]> {
  const { data } = await apiClient.post('/ApiSitesService/GetSiteRoutes', { SiteName: source });
  const result = Array.isArray(data?.result) ? data.result[0] : data;
  if ((Array.isArray(data?.result) && data.result[1] === false) || !result) {
    throw new Error(`Could not read routes for ${source}`);
  }
  const routes: unknown = typeof result.Routes === 'string' ? JSON.parse(result.Routes) : result.Routes;
  if (!Array.isArray(routes)) throw new Error(`Invalid route list for ${source}`);
  return routes.map(parseRouteEntry);
}

async function setSiteRoute({ source, dest, after }: RouteChange, expected: RouteEntry | undefined) {
  const { data } = await apiClient.post('/ApiSitesService/SetSiteRoute', {
    SourceSite: source,
    DestSite: dest,
    Speed: after?.speed ?? 0,
    Locked: after?.locked ?? false,
    AffilOnly: after?.affil_only ?? false,
    NoAffil: after?.no_affil ?? false,
    Expected: routeExpectation(expected),
  });
  const result = Array.isArray(data?.result) ? data.result[0] : data?.result ?? data;
  if (result !== true) throw new Error('slFTP refused the write: the route may have been changed by someone else');
}

interface RouteWrite {
  changes: RouteChange[];
  title: string;
  stopOnFailure?: boolean;
  isUndo?: boolean;
}

function useRouteWriter() {
  const queryClient = useQueryClient();
  const { mutate } = useMutation({
    mutationKey: ROUTE_WRITE_KEY,
    scope: { id: 'native-route-write' },
    mutationFn: ({ changes, stopOnFailure }: RouteWrite) => runRouteChanges(changes, { read: getSiteRoutes, write: setSiteRoute }, stopOnFailure ?? false),
    onSuccess: ({ confirmed, unchanged, failures, undo, unrestorable, remaining }, { title, isUndo }) => {
      const canUndo = !isUndo && undo.length > 0;
      const id = `native-route-${++nextRouteNotification}`;
      notifications.show({
        id,
        title: failures.length ? (isUndo ? 'Route undo incomplete' : 'Route changes incomplete') : title,
        color: failures.length ? 'red' : 'teal',
        autoClose: canUndo ? false : 10000,
        message: (
          <Stack gap={6} align="flex-start">
            <Text size="sm">{confirmed} {isUndo ? 'restored' : 'saved'}, {unchanged} unchanged, {failures.length} failed{remaining > 0 ? `, ${remaining} left to apply` : ''}.</Text>
            {failures.length > 0 && (
              <ScrollArea.Autosize mah={135} w="100%">
                {failures.map(({ route, reason }) => <Text key={route} size="xs">{route} · {reason}</Text>)}
              </ScrollArea.Autosize>
            )}
            {!isUndo && unrestorable.length > 0 && <Text size="xs">The API cannot restore the previous settings for {unrestorable.join(', ')}.</Text>}
            {canUndo && (
              <Button size="compact-xs" variant="light" onClick={() => {
                notifications.hide(id);
                mutate({ changes: undo, title: 'Route undo completed', isUndo: true });
              }}>
                {unrestorable.length ? 'Undo restorable changes' : failures.length ? 'Undo applied changes' : 'Undo'}
              </Button>
            )}
          </Stack>
        ),
      });
    },
    onSettled: async () => {
      await Promise.all([
        queryClient.invalidateQueries({ queryKey: ['routes'] }),
        queryClient.invalidateQueries({ queryKey: ['all-routes'] }),
      ]);
    },
  });
  return { write: mutate, writing: useIsMutating({ mutationKey: ROUTE_WRITE_KEY }) > 0 };
}

type RouteWriter = ReturnType<typeof useRouteWriter>;

async function fetchRouteSites(): Promise<Site[]> {
  const { data } = await apiClient.post('/ApiSitesService/GetSites', { Filter: '' });
  const result = Array.isArray(data?.result) ? data.result[0] : data;
  if ((Array.isArray(data?.result) && data.result[1] === false) || !result) throw new Error('Could not read the site list');
  const sites: unknown = typeof result.Sites === 'string' ? JSON.parse(result.Sites) : result.Sites;
  if (!Array.isArray(sites) || sites.some((site) => typeof site?.name !== 'string')) throw new Error('Invalid site list');
  return sites as Site[];
}

async function fetchAllRoutes(sites: Site[]) {
  const entries = await Promise.all(sites.map(async ({ name }) => [name, await getSiteRoutes(name)] as const));
  return new Map(entries);
}

function RouteChip({
  label,
  speed,
  locked,
  affilOnly,
  noAffil,
  speedColor,
  onEdit,
  onDelete,
  writing,
}: {
  label: string;
  speed: number;
  locked?: boolean;
  affilOnly?: boolean;
  noAffil?: boolean;
  speedColor: string;
  onEdit: () => void;
  onDelete: () => void;
  writing: boolean;
}) {
  const hasFlags = !!locked || !!affilOnly || !!noAffil;
  const borderColor = `var(--mantine-color-${speedColor}-6)`;

  return (
    <Paper
      withBorder
      p={6}
      radius="sm"
      style={{ minWidth: 150, borderColor, borderWidth: 1 }}
    >
      <Stack gap={4}>
        <Group justify="space-between" gap={8} wrap="nowrap">
          <Text size="xs" fw={600} truncate>
            {label}
          </Text>
          <Badge size="xs" color={speedColor} variant="filled">
            {speed}
          </Badge>
        </Group>

        <Group gap={3} wrap="wrap">
          {locked && <Badge size="xs" color="gray" variant="light">🔒 Locked</Badge>}
          {affilOnly && <Badge size="xs" color="blue" variant="light">👥 Affil</Badge>}
          {noAffil && <Badge size="xs" color="red" variant="light">🚫 NoAffil</Badge>}
          {!hasFlags && <Text size="xs" c="dimmed">No flags</Text>}
        </Group>

        <Group justify="flex-end" gap={4}>
          <ActionIcon size="xs" variant="subtle" color="blue" onClick={onEdit} disabled={writing}>
            <IconEdit size="0.65rem" />
          </ActionIcon>
          <ActionIcon size="xs" variant="subtle" color="red" onClick={onDelete} disabled={writing}>
            ×
          </ActionIcon>
        </Group>
      </Stack>
    </Paper>
  );
}

type SelectRoute = (source: string, dest: string, route: RouteEntry | undefined) => void;

function RouteEditor({ change, writer, onClose }: { change: RouteChange; writer: RouteWriter; onClose: () => void }) {
  const { before, source, dest } = change;
  const [speed, setSpeed] = useState<number | ''>(before?.speed ?? 5);
  const [locked, setLocked] = useState(!!before?.locked);
  const [affilOnly, setAffilOnly] = useState(!!before?.affil_only);
  const [noAffil, setNoAffil] = useState(!!before?.no_affil);
  const canSave = speed !== '' && Number.isInteger(speed) && speed >= 1 && speed <= 9 && !(affilOnly && noAffil);

  const save = () => {
    if (!canSave) return;
    writer.write({
      title: before ? 'Route updated' : 'Route created',
      changes: [{ ...change, after: { dest, speed, locked, affil_only: affilOnly, no_affil: noAffil } }],
    });
    onClose();
  };

  const remove = () => {
    writer.write({ title: 'Route deleted', changes: [{ ...change, after: undefined }] });
    onClose();
  };

  return (
    <Modal opened onClose={onClose} title={`${before ? 'Edit' : 'Create'} route · ${source} → ${dest}`} centered>
      <Stack gap="md">
        <NumberInput label="Speed (1–9)" value={speed} onChange={(value) => setSpeed(typeof value === 'number' ? value : '')} min={1} max={9} allowDecimal={false} />
        <Checkbox label="Locked" checked={locked} onChange={(event) => setLocked(event.currentTarget.checked)} description="Prevent automatic speed changes" />
        <Checkbox label="Affil Only" checked={affilOnly} onChange={(event) => setAffilOnly(event.currentTarget.checked)} description="Use for affiliated releases only" />
        <Checkbox label="No Affil" checked={noAffil} onChange={(event) => setNoAffil(event.currentTarget.checked)} description="Exclude affiliated releases" />
        {affilOnly && noAffil && <Text size="sm" c="red">Choose one affiliation flag.</Text>}
        {!canRestoreRoute(before) && <Text size="sm" c="dimmed">The API cannot restore this route’s current settings after a change.</Text>}
        <Group justify="space-between">
          {before && <Button variant="light" color="red" disabled={writer.writing} onClick={remove}>Delete route</Button>}
          <Group ml="auto">
            <Button variant="default" onClick={onClose}>Cancel</Button>
            <Button disabled={writer.writing || !canSave} onClick={save}>Save</Button>
          </Group>
        </Group>
      </Stack>
    </Modal>
  );
}

function IncomingRoutesList({ destSite, quickSpeed, allRoutes, writer, onSelect }: { destSite: string; quickSpeed: number; allRoutes: Map<string, RouteEntry[]>; writer: RouteWriter; onSelect: SelectRoute }) {
  // Filter incoming routes from the pre-loaded map
  const incomingRoutes: Array<RouteEntry & { source: string }> = [];
  allRoutes.forEach((routes, sourceSite) => {
    if (sourceSite === destSite) return;
    routes.filter(r => r.dest === destSite).forEach(r => {
      incomingRoutes.push({ ...r, source: sourceSite });
    });
  });

  const handleDrop = (e: React.DragEvent, destSite: string) => {
    e.preventDefault();
    const source = e.dataTransfer.getData('text/plain');
    if (writer.writing || !source || source === destSite) return;
    writer.write({ title: 'Route saved', changes: [{ source, dest: destSite, after: { dest: destSite, speed: quickSpeed } }] });
  };

  const handleDeleteRoute = (route: RouteEntry & { source: string }) => {
    writer.write({ title: 'Route deleted', changes: [{ source: route.source, dest: route.dest, before: route, after: undefined }] });
  };

  const getSpeedColor = (speed: number) => {
    if (speed >= 8) return 'green';
    if (speed >= 5) return 'blue';
    if (speed >= 3) return 'yellow';
    return 'red';
  };

	  return (
	    <>
	      <Group
	        gap="xs"
	        style={{ minHeight: 40 }}
	        onDragOver={(e) => e.preventDefault()}
	        onDrop={(e) => handleDrop(e, destSite)}
	        wrap="wrap"
	      >
	        {incomingRoutes && incomingRoutes.length > 0 ? (
	          incomingRoutes.map((route) => (
	            <Tooltip
	              key={route.source}
	              label={
	                <Stack gap={4}>
	                  <Text size="xs">{route.source} → {destSite}</Text>
	                  <Text size="xs">Speed: {route.speed}</Text>
	                  {route.locked && <Text size="xs" c="red">🔒 Locked</Text>}
	                  {route.affil_only && <Text size="xs" c="blue">👥 Affil Only</Text>}
	                  {route.no_affil && <Text size="xs" c="gray">🚫 No Affil</Text>}
	                </Stack>
	              }
	            >
	              <div>
	                <RouteChip
	                  label={route.source}
	                  speed={route.speed}
	                  locked={route.locked || false}
	                  affilOnly={route.affil_only || false}
	                  noAffil={route.no_affil || false}
	                  speedColor={getSpeedColor(route.speed)}
	                  onEdit={() => onSelect(route.source, destSite, route)}
	                  onDelete={() => handleDeleteRoute(route)}
	                  writing={writer.writing}
	                />
	              </div>
	            </Tooltip>
	          ))
	        ) : (
	          <Text size="sm" c="dimmed">Drop sites here to create incoming routes</Text>
	        )}
	      </Group>

    </>
  );
}

function RoutesList({ sourceSite, quickSpeed, writer, onSelect }: { sourceSite: string; quickSpeed: number; writer: RouteWriter; onSelect: SelectRoute }) {
  const { data: routes, isLoading, isError, refetch } = useQuery({
    queryKey: ['routes', sourceSite],
    queryFn: () => getSiteRoutes(sourceSite),
  });

  const handleDrop = (e: React.DragEvent, source: string) => {
    e.preventDefault();
    const dest = e.dataTransfer.getData('text/plain');
    if (writer.writing || !dest || source === dest) return;
    writer.write({ title: 'Route saved', changes: [{ source, dest, after: { dest, speed: quickSpeed } }] });
  };

  const handleDeleteRoute = (route: RouteEntry) => {
    writer.write({ title: 'Route deleted', changes: [{ source: sourceSite, dest: route.dest, before: route, after: undefined }] });
  };

  const getSpeedColor = (speed: number) => {
    if (speed >= 8) return 'green';
    if (speed >= 5) return 'blue';
    if (speed >= 3) return 'yellow';
    return 'red';
  };

  if (isLoading) return <Loader size="xs" />;
  if (isError && !routes) return <Button size="compact-xs" variant="light" onClick={() => void refetch()}>Retry loading routes</Button>;

	  return (
	    <>
	      <Group
	        gap="xs"
	        style={{ minHeight: 40 }}
	        onDragOver={(e) => e.preventDefault()}
	        onDrop={(e) => handleDrop(e, sourceSite)}
	        wrap="wrap"
	      >
	        {routes && routes.length > 0 ? (
	        routes.map((route) => (
	          <Tooltip
	            key={route.dest}
	            label={
	              <Stack gap={4}>
	                <Text size="xs">{sourceSite} → {route.dest}</Text>
	                <Text size="xs">Speed: {route.speed}</Text>
	                {route.locked && <Text size="xs" c="red">🔒 Locked</Text>}
	                {route.affil_only && <Text size="xs" c="blue">👥 Affil Only</Text>}
	                {route.no_affil && <Text size="xs" c="gray">🚫 No Affil</Text>}
	              </Stack>
	            }
	          >
	            <div>
	              <RouteChip
	                label={route.dest}
	                speed={route.speed}
	                locked={route.locked || false}
	                affilOnly={route.affil_only || false}
	                noAffil={route.no_affil || false}
	                speedColor={getSpeedColor(route.speed)}
	                onEdit={() => onSelect(sourceSite, route.dest, route)}
	                onDelete={() => handleDeleteRoute(route)}
		                writing={writer.writing}
	              />
	            </div>
	          </Tooltip>
	        ))
	        ) : (
	          <Text size="sm" c="dimmed">Drop sites here to create routes</Text>
	        )}
	      </Group>

    </>
  );
}

export function Routes() {
  const [selectedSources, setSelectedSources] = useState<string[]>([]);
  const [selectedDests, setSelectedDests] = useState<string[]>([]);
  const [bulkSpeed, setBulkSpeed] = useState<number | ''>(5);
  const [addBackRoutes, setAddBackRoutes] = useState(false);
  const [bulkLocked, setBulkLocked] = useState(false);
  const [bulkAffilOnly, setBulkAffilOnly] = useState(false);
  const [bulkNoAffil, setBulkNoAffil] = useState(false);
  const [viewMode, setViewMode] = useState<string>('matrix');
  const quickSpeed = 7;
  const writer = useRouteWriter();
  const [editing, setEditing] = useState<RouteChange | null>(null);
  const selectRoute: SelectRoute = (source, dest, before) => setEditing({ source, dest, before, after: before });
  const queryClient = useQueryClient();
  const [routeDirection, setRouteDirection] = useState<'outgoing' | 'incoming'>('incoming');
  const [paletteFilter, setPaletteFilter] = useState('');
  const matrixViewportRef = useRef<HTMLDivElement>(null);
  const isDraggingSiteRef = useRef(false);

  const [exportLoading, setExportLoading] = useState(false);
  const [importLoading, setImportLoading] = useState(false);
  const [importPreview, setImportPreview] = useState<(Awaited<ReturnType<typeof previewRouteChanges>> & { fileName: string }) | null>(null);
  const fileResetRef = useRef<() => void>(null);

  const { data: sites, isLoading: sitesLoading, isError: sitesError, refetch: refreshSites } = useQuery({
    queryKey: ['sites'],
    queryFn: fetchRouteSites,
  });

  const handleExport = async () => {
    if (!sites) return;
    setExportLoading(true);
    try {
      const exportData = Object.fromEntries(await fetchAllRoutes(await fetchRouteSites()));
      const jsonStr = JSON.stringify(exportData, null, 2);
      const blob = new Blob([jsonStr], { type: 'application/json' });
      const url = URL.createObjectURL(blob);
      const link = document.createElement('a');
      link.href = url;
      link.download = 'slftp-routes-backup.json';
      document.body.appendChild(link);
      link.click();
      document.body.removeChild(link);
      URL.revokeObjectURL(url);
      
      notifications.show({ title: 'Success', message: 'Routes exported successfully.', color: 'green' });
    } catch (e) {
      console.error('Export failed', e);
      notifications.show({ title: 'Error', message: 'Failed to export routes', color: 'red' });
    } finally {
      setExportLoading(false);
    }
  };

  const handleImport = async (file: File | null) => {
    if (!file || !sites) return;
    fileResetRef.current?.();
    setImportLoading(true);
    try {
      const [contents, currentSites] = await Promise.all([file.text(), fetchRouteSites()]);
      const changes = parseRouteImport(JSON.parse(contents), currentSites.map((site) => site.name));
      setImportPreview({ fileName: file.name, ...await previewRouteChanges(changes, getSiteRoutes) });
    } catch (error) {
      notifications.show({ title: 'Could not preview route import', message: error instanceof Error ? error.message : String(error), color: 'red' });
    } finally {
      setImportLoading(false);
    }
  };

  const { data: allRoutesMap, isLoading: allRoutesLoading, isError: allRoutesError, refetch: refreshAllRoutes } = useQuery({
    queryKey: ['all-routes', sites?.map((site) => site.name)],
    queryFn: () => fetchAllRoutes(sites ?? []),
    enabled: !!sites && (viewMode === 'matrix' || (routeDirection === 'incoming' && viewMode === 'sites')),
  });

  const bulkChanges = new Map<string, RouteChange>();
  if (bulkSpeed !== '' && Number.isInteger(bulkSpeed) && bulkSpeed >= 1 && bulkSpeed <= 9 && !(bulkAffilOnly && bulkNoAffil)) {
    const addRoute = (source: string, dest: string) => {
      bulkChanges.set(JSON.stringify([source, dest]), {
        source, dest,
        after: { dest, speed: bulkSpeed, locked: bulkLocked, affil_only: bulkAffilOnly, no_affil: bulkNoAffil },
      });
    };
    for (const source of selectedSources) {
      for (const dest of selectedDests) {
        if (source === dest) continue;
        addRoute(source, dest);
        if (addBackRoutes) addRoute(dest, source);
      }
    }
  }

  const handleBulkSetRoutes = () => {
    writer.write({ changes: [...bulkChanges.values()], title: 'Bulk operation completed' });
    setSelectedSources([]);
    setSelectedDests([]);
  };

  const visibleSites = useMemo(() => {
    return (sites || []).filter((s) => s.name.toLowerCase() !== 'slftp');
  }, [sites]);
  const siteOptions = useMemo(() => visibleSites.map((s) => s.name), [visibleSites]);
  const paletteSites = useMemo(() => {
    const q = paletteFilter.trim().toLowerCase();
    if (!q) return visibleSites;
    return visibleSites.filter((s) => s.name.toLowerCase().includes(q));
  }, [paletteFilter, visibleSites]);

  if (sitesLoading) return <Center h={400}><Loader size="xl" /></Center>;
  if (sitesError && !sites) return <Alert color="orange">Could not load sites. <Button size="compact-xs" onClick={() => void refreshSites()}>Retry</Button></Alert>;

  const matrixHeight = 'calc(100vh - 220px)';

  const handleMatrixDragOver = (e: React.DragEvent) => {
    if (!isDraggingSiteRef.current) return;
    const viewport = matrixViewportRef.current;
    if (!viewport) return;

    const rect = viewport.getBoundingClientRect();
    const y = e.clientY - rect.top;
    const edge = 60;
    const step = 18;

    if (y < edge) viewport.scrollTop -= step;
    else if (y > rect.height - edge) viewport.scrollTop += step;
  };

  return (
    <Stack gap="md">
      <PageHeader tab="routes" title="Routes" actions={(
        <Group gap="xs">
            <Button
              variant="default"
              size="sm"
              leftSection={<IconDownload size="1rem" />}
              loading={exportLoading}
              disabled={!sites || writer.writing}
              onClick={handleExport}
            >
              Export JSON
            </Button>
            <FileButton onChange={handleImport} resetRef={fileResetRef} accept=".json,application/json">
              {(props) => (
                <Button
                  {...props}
                  variant="default"
                  size="sm"
                  leftSection={<IconUpload size="1rem" />}
                  loading={importLoading}
                  disabled={!sites || writer.writing}
                >
                  Import JSON
                </Button>
              )}
            </FileButton>
          </Group>
      )} />
      <Group justify="flex-end">
        <SegmentedControl
          value={viewMode}
          onChange={setViewMode}
          data={[
            { label: 'Bulk Operations', value: 'bulk' },
            { label: 'Route Matrix', value: 'matrix' },
            { label: 'Site View', value: 'sites' },
          ]}
        />
      </Group>

      {editing && <RouteEditor change={editing} writer={writer} onClose={() => setEditing(null)} />}

      <Modal opened={!!importPreview} onClose={() => setImportPreview(null)} title="Preview route import" size="lg" centered>
        {importPreview && (
          <Stack gap="md">
            <Text size="sm">{importPreview.fileName} · {importPreview.planned.length} changes, {importPreview.unchanged} unchanged</Text>
            {importPreview.planned.length > 0 && (
              <ScrollArea.Autosize mah={400}>
                <Table>
                  <Table.Thead><Table.Tr><Table.Th>Route</Table.Th><Table.Th>Current</Table.Th><Table.Th>After import</Table.Th></Table.Tr></Table.Thead>
                  <Table.Tbody>
                    {importPreview.planned.map((change) => (
                      <Table.Tr key={JSON.stringify([change.source, change.dest])}>
                        <Table.Td>{routeLabel(change)}</Table.Td>
                        <Table.Td>
                          {routeState(change.before)}
                          {!canRestoreRoute(change.before) && <Text size="xs" c="dimmed">Cannot restore through the API</Text>}
                        </Table.Td>
                        <Table.Td>{routeState(change.after)}</Table.Td>
                      </Table.Tr>
                    ))}
                  </Table.Tbody>
                </Table>
              </ScrollArea.Autosize>
            )}
            <Group justify="flex-end">
              <Button variant="default" onClick={() => setImportPreview(null)}>Cancel</Button>
              <Button disabled={!importPreview.planned.length || writer.writing} onClick={() => {
                writer.write({ changes: importPreview.planned, title: 'Route import completed', stopOnFailure: true });
                setImportPreview(null);
              }}>Apply changes</Button>
            </Group>
          </Stack>
        )}
      </Modal>

      {viewMode === 'bulk' && (
        <Stack gap="md">
          <Card shadow="sm" padding="lg" radius="md" withBorder>
            <Stack gap="md">
              <Group gap="xs">
                <IconBolt size="1.5rem" />
                <Text fw={600} size="lg">Bulk Route Operations</Text>
              </Group>
              <Text size="sm" c="gray.6">Create multiple routes at once. Select sources and destinations, then apply speed to all combinations.</Text>

              <Group grow align="flex-start">
                <Stack gap="xs">
                  <Text fw={500}>Source Sites ({selectedSources.length} selected)</Text>
                  <MultiSelect
                    data={siteOptions}
                    value={selectedSources}
                    onChange={setSelectedSources}
                    placeholder="Select source sites..."
                    searchable
                    clearable
                    maxDropdownHeight={300}
                  />
                </Stack>

                <Stack gap="xs">
                  <Text fw={500}>Destination Sites ({selectedDests.length} selected)</Text>
                  <MultiSelect
                    data={siteOptions}
                    value={selectedDests}
                    onChange={setSelectedDests}
                    placeholder="Select destination sites..."
                    searchable
                    clearable
                    maxDropdownHeight={300}
                  />
                </Stack>
              </Group>

              <Group align="flex-end">
                <NumberInput
                  label="Speed (1-9)"
                  value={bulkSpeed}
                  onChange={(val) => setBulkSpeed(typeof val === 'number' ? val : '')}
                  min={1}
                  max={9}
                  w={120}
                  size="sm"
                />
                <Checkbox
                  label="Add back routes (bidirectional)"
                  checked={addBackRoutes}
                  onChange={(e) => setAddBackRoutes(e.currentTarget.checked)}
                  description="Creates routes in both directions"
                />
              </Group>

              <Group gap="md">
                <Checkbox label="Locked" checked={bulkLocked} onChange={(e) => setBulkLocked(e.currentTarget.checked)} />
                <Checkbox label="Affil Only" checked={bulkAffilOnly} onChange={(e) => setBulkAffilOnly(e.currentTarget.checked)} />
                <Checkbox label="No Affil" checked={bulkNoAffil} onChange={(e) => setBulkNoAffil(e.currentTarget.checked)} />
              </Group>

              <Group>
                <Button
                  onClick={handleBulkSetRoutes}
                  disabled={bulkChanges.size === 0}
                  loading={writer.writing}
                  size="lg"
                  leftSection={<IconBolt size="1.2rem" />}
                >
                  Save {bulkChanges.size} Routes
                </Button>
                <Button
                  variant="light"
                  onClick={() => {
                    setSelectedSources([]);
                    setSelectedDests([]);
                    setBulkSpeed(5);
                    setAddBackRoutes(false);
                    setBulkLocked(false);
                    setBulkAffilOnly(false);
                    setBulkNoAffil(false);
                  }}
                >
                  Clear All
                </Button>
              </Group>

              {selectedSources.length > 0 && selectedDests.length > 0 && (
                <Card withBorder bg="blue.0" p="sm">
                  <Text size="sm" fw={500}>Preview:</Text>
                  <Text size="xs" c="gray.7">
                    Will create routes from {selectedSources.join(', ')} → {selectedDests.join(', ')}
                    {addBackRoutes && ' (and back routes)'}
                  </Text>
                </Card>
              )}
            </Stack>
          </Card>
        </Stack>
      )}

      {viewMode === 'matrix' && (
        <Stack gap="sm">
          {allRoutesError && (
            <Alert color="orange">Could not refresh all routes. {allRoutesMap ? 'Showing the last complete route list. ' : ''}
              <Button size="compact-xs" variant="light" onClick={() => void refreshAllRoutes()}>Retry</Button>
            </Alert>
          )}
          {allRoutesLoading && <Center h={160}><Loader /></Center>}
          {allRoutesMap && <NativeRouteGrid siteNames={siteOptions} routes={allRoutesMap} onSelect={selectRoute} disabled={writer.writing} />}
        </Stack>
      )}

      {viewMode === 'sites' && (
        <Group align="flex-start" gap="md">
          <Card shadow="sm" padding="md" radius="md" withBorder style={{ width: 200, position: 'sticky', top: 'var(--mantine-spacing-md)' }}>
            <Stack gap="md">
              <Group gap="xs">
                <Text fw={600}>Sites Palette</Text>
              </Group>
              <TextInput
                placeholder="Filter sites..."
                value={paletteFilter}
                onChange={(e) => setPaletteFilter(e.currentTarget.value)}
                leftSection={<IconSearch size="1rem" />}
                rightSection={
                  paletteFilter ? (
                    <CloseButton aria-label="Clear filter" onClick={() => setPaletteFilter('')} />
                  ) : null
                }
                size="xs"
              />
              <Text size="xs" c="gray.6">Drag sites to rows →</Text>
              <ScrollArea h={matrixHeight}>
                <Stack gap="xs">
                  {paletteSites.map((site) => (
                    <Badge
                      key={site.name}
                      size="lg"
                      variant="light"
                      color="cyan"
                      draggable
                      onDragStart={(e) => {
                        isDraggingSiteRef.current = true;
                        e.dataTransfer.setData('text/plain', site.name);
                        e.dataTransfer.effectAllowed = 'copy';
                      }}
                      onDragEnd={() => {
                        isDraggingSiteRef.current = false;
                      }}
                      style={{ cursor: 'grab', width: '100%', justifyContent: 'center' }}
                    >
                      {site.name}
                    </Badge>
                  ))}
                </Stack>
              </ScrollArea>
            </Stack>
          </Card>

          <Card shadow="sm" padding="lg" radius="md" withBorder style={{ flex: 1 }}>
            <Stack gap="md">
              <Group justify="space-between">
                <Group gap="xs">
                  <IconGridDots size="1.5rem" />
                  <Text fw={600} size="lg">Routes by site</Text>
                </Group>
                <Group gap="md">
                  <Group gap="xs">
                    <Text size="sm" fw={500}>Direction:</Text>
                    <SegmentedControl
                      value={routeDirection}
                      onChange={(val) => setRouteDirection(val as 'outgoing' | 'incoming')}
                      data={[
                        { label: 'Outgoing →', value: 'outgoing' },
                        { label: '← Incoming', value: 'incoming' },
                      ]}
                      size="xs"
                    />
                  </Group>
                  <Button
                    variant="light"
                    size="xs"
                    onClick={() => {
                      if (routeDirection === 'incoming') void refreshAllRoutes();
                      else void queryClient.invalidateQueries({ queryKey: ['routes'] });
                    }}
                    leftSection={<IconRefresh size="1rem" />}
                  >
                    Refresh
                  </Button>
                </Group>
              </Group>
              <Text size="sm" c="gray.6">
                🎯 Drag sites from palette to rows to create routes • {routeDirection === 'outgoing' ? 'Click pencil to edit speed/locked/affil flags' : 'Click pencil to edit incoming route flags'} • Click × to delete
              </Text>

              {routeDirection === 'incoming' && allRoutesError && (
                <Alert color="orange">Could not refresh all routes. {allRoutesMap ? 'Showing the last complete route list. ' : ''}
                  <Button size="compact-xs" variant="light" onClick={() => void refreshAllRoutes()}>Retry</Button>
                </Alert>
              )}
              <ScrollArea h={matrixHeight} viewportRef={matrixViewportRef}>
                <div onDragOver={handleMatrixDragOver}>
                  <Table striped highlightOnHover withTableBorder withColumnBorders>
                    <Table.Thead>
                      <Table.Tr>
                        <Table.Th style={{ position: 'sticky', left: 0, background: 'var(--mantine-color-body)', zIndex: 1, minWidth: 120 }}>
                          <Text fw={700}>{routeDirection === 'outgoing' ? 'Source' : 'Destination'}</Text>
                        </Table.Th>
                        <Table.Th>
                          <Text fw={700}>
                            {routeDirection === 'outgoing'
                              ? 'Destinations → Routes (drop here to create)'
                              : '← Sources / Incoming Routes (drop here to create)'}
                          </Text>
                        </Table.Th>
                      </Table.Tr>
                    </Table.Thead>
                    <Table.Tbody>
                      {visibleSites.map((site) => (
                        <Table.Tr key={`${site.name}-${routeDirection}`}>
                          <Table.Td style={{ position: 'sticky', left: 0, background: 'var(--mantine-color-body)', zIndex: 1, fontWeight: 600 }}>
                            <Badge size="lg" variant="dot" color="blue">{site.name}</Badge>
                          </Table.Td>
                          <Table.Td style={{ minWidth: 400 }}>
                            {routeDirection === 'outgoing' ? (
                              <RoutesList
                                sourceSite={site.name}
                                quickSpeed={quickSpeed}
                                writer={writer}
                                onSelect={selectRoute}
                              />
                            ) : allRoutesLoading ? (
                              <Loader size="xs" />
                            ) : allRoutesMap && (
                              <IncomingRoutesList
                                destSite={site.name}
                                quickSpeed={quickSpeed}
                                writer={writer}
                                onSelect={selectRoute}
                                allRoutes={allRoutesMap}
                              />
                            )}
                          </Table.Td>
                        </Table.Tr>
                      ))}
                    </Table.Tbody>
                  </Table>
                </div>
              </ScrollArea>
            </Stack>
          </Card>
        </Group>
      )}
    </Stack>
  );
}
