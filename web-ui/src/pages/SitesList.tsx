import { PageHeader } from '../components/PageHeader';
import { Card, Alert, Loader, Center, Group, ActionIcon, Tooltip, Text, TextInput, Modal, NumberInput, Button, Stack, Switch, Select, SegmentedControl, SimpleGrid, Progress, ScrollArea } from '@mantine/core';
import { useMediaQuery } from '@mantine/hooks';
import { IconSearch, IconRefresh, IconBolt, IconTrash, IconPlus, IconX, IconCoins, IconServer, IconPlugConnected, IconPlugConnectedX, IconPlugOff, IconAlertTriangle, IconArrowsExchange, IconArrowUp, IconArrowDown } from '@tabler/icons-react';
import { useQuery, useMutation, useQueryClient } from '@tanstack/react-query';
import { useEffect, useMemo, useRef, useState } from 'react';
import { Link, useNavigate } from 'react-router-dom';
import { apiClient } from '../api/client';
import type { Site } from '../api/client';
import { notifications } from '@mantine/notifications';
import { Motion } from '../components/motion/Motion';
import { LiveNumber } from '../components/motion/LiveNumber';
import { localTransition, rowMotion } from '../components/motion/useFancyMotion';
import { StatTile } from './_shared/StatTile';
import { useRowLight } from './_shared/useRowLight';
import '../components/palette.css';
import './_shared/RowLight.css';
import './_sites/Sites.css';

const STATUS_LOOK = {
  UP: { label: 'Up', tone: 'success', state: 'full', icon: IconPlugConnected },
  DOWN: { label: 'Down', tone: 'danger', state: 'none', icon: IconPlugConnectedX },
  DOWN_BY_USER: { label: 'Disabled', tone: 'muted', state: 'disabled', icon: IconPlugOff },
  UNKNOWN: { label: 'Unknown', tone: 'warning', state: 'unknown', icon: IconAlertTriangle },
} as const;

const lookOf = (status: string) => STATUS_LOOK[status as keyof typeof STATUS_LOOK] ?? STATUS_LOOK.UNKNOWN;

function StatusChip({ status, size }: { status: string; size: number }) {
  const look = lookOf(status);
  return (
    <span className="st-conn" data-tone={look.tone} data-state={look.state} style={{ width: size, height: size }} title={look.label}>
      <look.icon size={Math.round(size * 0.55)} aria-hidden="true" />
    </span>
  );
}

function NameBlock({ site }: { site: Site }) {
  const look = lookOf(site.status);
  return (
    <span className="st-name-stack">
      <Text component={Link} to={`/sites/${encodeURIComponent(site.name)}`} className="st-name-text" data-disabled={look.state === 'disabled'} onClick={(e) => e.stopPropagation()}>
        {site.name}
      </Text>
      <span className="st-name-status" data-tone={look.tone}>
        {look.label}
        {site.ircnick?.trim() && <span className="st-match">· {site.ircnick.trim()}</span>}
      </span>
    </span>
  );
}

function Transfers({ site }: { site: Site }) {
  return (
    <span className="st-slots">
      <span className="st-slot" data-kind="down" title="Active / max downloads">
        <IconArrowDown size={13} aria-hidden="true" />{site.num_dn ?? 0}/{site.max_dn ?? site.slots ?? 0}
      </span>
      <span className="st-slot" data-kind="up" title="Active / max uploads">
        <IconArrowUp size={13} aria-hidden="true" />{site.num_up ?? 0}/{site.max_up || '-'}
      </span>
    </span>
  );
}

function FreeSlots({ site }: { site: Site }) {
  const share = site.slots > 0 ? Math.min(100, (site.freeslots / site.slots) * 100) : 0;
  return (
    <Stack gap={4} align="center" miw={72}>
      <Text size="sm" fw={600} style={{ fontVariantNumeric: 'tabular-nums' }}>{site.freeslots} / {site.slots ?? '-'}</Text>
      <Progress value={share} size="sm" radius="xl" w={72} color={share > 50 ? 'teal' : share > 0 ? 'yellow' : 'red'} aria-label="Free slots" />
    </Stack>
  );
}

const CREDITS_REFRESH_MS = 60 * 60 * 1000;

type SiteCreditsResponse = {
  SiteName?: string;
  Ok?: boolean;
  Message?: string;
  Credits?: string;
  Ratio?: string;
  StatLine?: string;
};

export function SitesList() {
  const queryClient = useQueryClient();
  const navigate = useNavigate();
  const rowLight = useRowLight();
  const wide = useMediaQuery('(min-width: 75em)', true, { getInitialValueInEffect: false });
  const [search, setSearch] = useState('');
  const [statusFilter, setStatusFilter] = useState('all');
  const [sortBy, setSortBy] = useState('name');
  const [siteCredits, setSiteCredits] = useState<Record<string, SiteCreditsResponse & { fetchedAtMs: number }>>({});
  const [creditsLoadingSite, setCreditsLoadingSite] = useState<string | null>(null);
  const creditsInFlightRef = useRef<Set<string>>(new Set());
  const autoCreditsRunRef = useRef(false);
  const siteCreditsRef = useRef(siteCredits);

  useEffect(() => {
    siteCreditsRef.current = siteCredits;
  }, [siteCredits]);

  // Add Site Modal States
  const [addSiteModalOpened, setAddSiteModalOpened] = useState(false);
  const [newSiteName, setNewSiteName] = useState('');
  const [newSiteHost, setNewSiteHost] = useState('');
  const [newSitePort, setNewSitePort] = useState<number | ''>(21);
  const [newSiteUsername, setNewSiteUsername] = useState('');
  const [newSitePassword, setNewSitePassword] = useState('');
  const [newSiteSsl, setNewSiteSsl] = useState(false);

  // Delete Site Confirmation Modal
  const [deleteSiteModalOpened, setDeleteSiteModalOpened] = useState(false);
  const [siteToDelete, setSiteToDelete] = useState<string | null>(null);

  // Fetch Sites
  const { data, isLoading, error } = useQuery({
    queryKey: ['sites'],
    queryFn: async () => {
      const res = await apiClient.post('/ApiSitesService/GetSites', { Filter: '' });
      
      let responseData = res.data;
      if (res.data.result && Array.isArray(res.data.result)) {
        responseData = res.data.result[0];
      }

      const rawSites = responseData.Sites;
      const sites: unknown = typeof rawSites === 'string' ? JSON.parse(rawSites) : rawSites;
      if (!Array.isArray(sites)) throw new Error('Invalid sites response');
      return sites as Site[];
    },
    refetchInterval: 30000,
    refetchOnWindowFocus: false,
  });

  const testSiteMutation = useMutation({
    mutationFn: async (siteName: string) => {
      await apiClient.post('/ApiSitesService/ExecuteIrcCommand', { Command: `bnctest ${siteName}` });
    },
    onSuccess: (_, siteName) => {
      notifications.show({
        title: 'BNC Test Started',
        message: `Running !bnctest ${siteName} - Check IRC for detailed results (IP, ping times)`,
        color: 'blue',
        autoClose: 8000,
      });
      queryClient.invalidateQueries({ queryKey: ['sites'] });
    },
    onError: (err) => {
      notifications.show({ title: 'Error', message: err.message, color: 'red' });
    }
  });

  const ghostMutation = useMutation({
    mutationFn: async (siteName: string) => {
      await apiClient.post('/ApiSitesService/GhostSite', { SiteName: siteName });
    },
    onSuccess: (_, siteName) => {
      notifications.show({ title: 'Ghost kill', message: `Ghost sessions on ${siteName} terminated.`, color: 'blue' });
    },
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' })
  });

  const fetchCredits = async (siteName: string, forceRefresh: boolean, silent: boolean, cancelCheck?: () => boolean): Promise<SiteCreditsResponse> => {
    const res = await apiClient.post('/ApiSitesService/GetSiteCredits', { SiteName: siteName, ForceRefresh: forceRefresh });
    if (cancelCheck?.()) return res.data.result?.[0] || res.data;
    const data: SiteCreditsResponse = res.data.result?.[0] || res.data;
    setSiteCredits((prev) => ({ ...prev, [siteName]: { ...data, fetchedAtMs: Date.now() } }));
    if (!silent && data?.Ok === false) {
      notifications.show({
        title: 'SITE STAT',
        message: data.Message || `Failed to fetch credits/ratio for ${siteName}`,
        color: 'red',
      });
    }
    return data;
  };

  const fetchCreditsMutation = useMutation({
    mutationFn: async (siteName: string) => fetchCredits(siteName, true, false),
    onMutate: (siteName) => setCreditsLoadingSite(siteName),
    onError: (err, siteName) => {
      notifications.show({ title: 'Error', message: err.message || `Failed to fetch credits/ratio for ${siteName}`, color: 'red' });
    },
    onSettled: () => setCreditsLoadingSite(null),
  });

  // Auto-refresh credits/ratio at most once per hour per site (independent of the 30s sites refresh)
  const [autoCreditsTick, setAutoCreditsTick] = useState(0);

  // Tick every minute to pick up stale sites even without navigation/reload
  useEffect(() => {
    const id = window.setInterval(() => setAutoCreditsTick((t) => t + 1), 60 * 1000);
    return () => window.clearInterval(id);
  }, []);

  const addSiteMutation = useMutation({
    mutationFn: async (payload: { name: string; host: string; port: number; username: string; password: string; sslEnabled: boolean }) => {
      await apiClient.post('/ApiSitesService/AddSite', {
        Name: payload.name,
        Host: payload.host,
        Port: payload.port,
        Username: payload.username,
        Password: payload.password,
        SslEnabled: payload.sslEnabled
      });
    },
    onSuccess: () => {
      notifications.show({ title: 'Site added', message: 'New site created successfully.', color: 'green' });
      queryClient.invalidateQueries({ queryKey: ['sites'] });
      setAddSiteModalOpened(false);
      setNewSiteName('');
      setNewSiteHost('');
      setNewSitePort(21);
      setNewSiteUsername('');
      setNewSitePassword('');
      setNewSiteSsl(false);
    },
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' })
  });

  const deleteSiteMutation = useMutation({
    mutationFn: async (siteName: string) => {
      await apiClient.post('/ApiSitesService/DeleteSite', { SiteName: siteName });
    },
    onSuccess: (_, siteName) => {
      notifications.show({ title: 'Site deleted', message: `Site ${siteName} removed.`, color: 'green' });
      queryClient.invalidateQueries({ queryKey: ['sites'] });
    },
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' })
  });

  const handleAddSite = () => {
    if (!newSiteName.trim() || !newSiteHost.trim() || newSitePort === '') return;
    addSiteMutation.mutate({
      name: newSiteName,
      host: newSiteHost,
      port: newSitePort,
      username: newSiteUsername,
      password: newSitePassword,
      sslEnabled: newSiteSsl
    });
  };

  const sitesWithoutSlftp = useMemo(() => (
    data?.filter(site => site.name.toLowerCase() !== 'slftp') || []
  ), [data]);

  const filteredSites = useMemo(() => {
    const term = search.trim().toLowerCase();
    return sitesWithoutSlftp
      .filter(site => site.name.toLowerCase().includes(term)
        && (statusFilter === 'all' || site.status === statusFilter))
      .sort((a, b) => {
        const byName = a.name.localeCompare(b.name);
        switch (sortBy) {
          case 'active': {
            const activeA = (a.num_dn ?? 0) + (a.num_up ?? 0);
            const activeB = (b.num_dn ?? 0) + (b.num_up ?? 0);
            return activeB - activeA || byName;
          }
          case 'free':
            return b.freeslots - a.freeslots || byName;
          case 'status':
            return a.status.localeCompare(b.status) || byName;
          default:
            return byName;
        }
      });
  }, [sitesWithoutSlftp, search, statusFilter, sortBy]);

  const creditsSitesKey = useMemo(() => sitesWithoutSlftp.map(s => s.name).join('|'), [sitesWithoutSlftp]);

  // Background fetch: only for sites missing/stale credits, sequentially to avoid bursts
  useEffect(() => {
    if (autoCreditsRunRef.current) return;
    autoCreditsRunRef.current = true;

    let cancelled = false;
    const run = async () => {
      const now = Date.now();
      for (const s of sitesWithoutSlftp) {
        if (cancelled) return;
        const existing = siteCreditsRef.current[s.name];
        if (!existing || (now - existing.fetchedAtMs) > CREDITS_REFRESH_MS) {
          if (creditsInFlightRef.current.has(s.name)) continue;
          creditsInFlightRef.current.add(s.name);
          try {
            await fetchCredits(s.name, false, true, () => cancelled);
          } catch {
            // silent in background
          } finally {
            creditsInFlightRef.current.delete(s.name);
          }
        }
      }
    };
    run()
      .catch(() => {})
      .finally(() => {
        autoCreditsRunRef.current = false;
      });

    return () => {
      cancelled = true;
    };
  }, [autoCreditsTick, creditsSitesKey, sitesWithoutSlftp]);

  if (isLoading) return <Center h={400}><Loader size="xl" /></Center>;
  if (error && !data) return <Alert color="red" title="Error">Could not load sites</Alert>;

  const count = (status: Site['status']) => sitesWithoutSlftp.filter((site) => site.status === status).length;
  const counts = { up: count('UP'), down: count('DOWN'), disabled: count('DOWN_BY_USER'), unknown: count('UNKNOWN') };
  const transfers = sitesWithoutSlftp.reduce((sum, site) => sum + (site.num_dn ?? 0) + (site.num_up ?? 0), 0);
  const freeSlots = sitesWithoutSlftp.reduce((sum, site) => sum + (site.freeslots ?? 0), 0);

  const segment = (value: string, label: string, amount: number, danger = false) => ({
    value,
    label: <span className="st-seg-label">{label} <span className="st-seg-count" data-tone={danger ? 'danger' : undefined}>{amount}</span></span>,
  });

  const credits = (name: string) => (siteCredits[name]?.Ok ? (
    <span className="st-credits">
      <span className="st-credits-value">{siteCredits[name].Credits || '-'}</span>
      <span className="st-credits-ratio">{siteCredits[name].Ratio || '-'}</span>
    </span>
  ) : <Text size="sm" c="dimmed">-</Text>);

  const rank = (site: Site) => ((site.ranklock ?? 0) === 0
    ? <span className="st-badge" data-tone="neutral">Dynamic</span>
    : <span className="st-badge" data-tone="warning">{site.ranklock}</span>);

  const actions = (site: Site) => (
    <Group gap="xs" wrap="nowrap" justify="flex-end" onClick={(e) => e.stopPropagation()}>
      <Tooltip label="Run BNC Test (!bnctest)">
        <ActionIcon aria-label={`Run BNC test on ${site.name}`} variant="light" color="blue" onClick={() => testSiteMutation.mutate(site.name)}>
          <IconBolt size="1rem" />
        </ActionIcon>
      </Tooltip>
      <Tooltip label="Fetch credits/ratio (SITE STAT)">
        <ActionIcon
          aria-label={`Fetch credits of ${site.name}`}
          variant="light"
          color="grape"
          loading={creditsLoadingSite === site.name}
          onClick={() => fetchCreditsMutation.mutate(site.name)}
        >
          <IconCoins size="1rem" />
        </ActionIcon>
      </Tooltip>
      <Tooltip label="Kill ghost connections">
        <ActionIcon aria-label={`Kill ghost connections of ${site.name}`} variant="light" color="orange" onClick={() => ghostMutation.mutate(site.name)}>
          <IconTrash size="1rem" />
        </ActionIcon>
      </Tooltip>
      <Tooltip label="Delete site">
        <ActionIcon aria-label={`Delete ${site.name}`} variant="light" color="red" onClick={() => {
          setSiteToDelete(site.name);
          setDeleteSiteModalOpened(true);
        }}>
          <IconX size="1rem" />
        </ActionIcon>
      </Tooltip>
    </Group>
  );

  const open = (name: string) => navigate(`/sites/${encodeURIComponent(name)}`);
  const empty = <Text c="dimmed" ta="center" py="xl">No sites found</Text>;

  return (
    <Stack gap="md">
      <PageHeader tab="sites" title="Sites" actions={(
        <Button className="hover-lift glow-btn" leftSection={<IconPlus size="1rem" />} onClick={() => setAddSiteModalOpened(true)}>
          Add Site
        </Button>
      )} />

      <SimpleGrid cols={{ base: 2, md: 4 }} spacing="md">
        <StatTile label="Sites" icon={IconServer} color="#3b82f6" value={<LiveNumber value={sitesWithoutSlftp.length} />} sub="configured" />
        <StatTile label="Online" icon={IconPlugConnected} color="#10b981" value={<LiveNumber value={counts.up} />} sub={`${counts.disabled} disabled`} />
        <StatTile label="Down" icon={IconPlugConnectedX} color="#ef4444" value={<LiveNumber value={counts.down} />} sub={counts.unknown ? `${counts.unknown} unknown` : 'sites not reachable'} />
        <StatTile label="Active transfers" icon={IconArrowsExchange} color="#22d3ee" value={<LiveNumber value={transfers} />} sub={`${freeSlots.toLocaleString()} free slots`} />
      </SimpleGrid>

      <Card radius="lg" p="md" className="vision-card st-form">
        <Group gap="sm" align="center" wrap="wrap">
          <TextInput
            aria-label="Search sites"
            placeholder="Search site..."
            leftSection={<IconSearch size="0.9rem" />}
            value={search}
            onChange={(e) => setSearch(e.currentTarget.value)}
            style={{ flex: '1 1 220px' }}
          />
          <SegmentedControl
            aria-label="Filter by status"
            className="st-seg"
            value={statusFilter}
            onChange={(value) => localTransition(() => setStatusFilter(value))}
            data={[
              segment('all', 'All', sitesWithoutSlftp.length),
              segment('UP', 'Up', counts.up),
              segment('DOWN', 'Down', counts.down, counts.down > 0),
              segment('DOWN_BY_USER', 'Disabled', counts.disabled),
              ...(counts.unknown || statusFilter === 'UNKNOWN' ? [segment('UNKNOWN', 'Unknown', counts.unknown)] : []),
            ]}
          />
          <Select
            aria-label="Sort sites"
            value={sortBy}
            allowDeselect={false}
            onChange={(value) => localTransition(() => setSortBy(value ?? 'name'))}
            data={[
              { value: 'name', label: 'Sort by name' },
              { value: 'status', label: 'Sort by status' },
              { value: 'active', label: 'Most active transfers' },
              { value: 'free', label: 'Most free slots' },
            ]}
          />
          <ActionIcon aria-label="Refresh sites" variant="light" size="lg" onClick={() => queryClient.invalidateQueries({ queryKey: ['sites'] })}>
            <IconRefresh size="1.1rem" />
          </ActionIcon>
        </Group>
      </Card>

      {error && (
        <Alert color="yellow">Could not refresh sites. Showing the last loaded list.</Alert>
      )}

      {wide ? (
        <Card radius="lg" p={0} className="vision-card">
          {filteredSites.length === 0 ? empty : (
            <ScrollArea>
              <table className="st-table">
                <thead>
                  <tr>
                    <th className="st-col-name">Site</th>
                    <th className="st-center">Transfers</th>
                    <th className="st-center">Free slots</th>
                    <th className="st-center">Credits (ratio)</th>
                    <th className="st-center">Rank</th>
                    <th className="st-right st-col-actions"><span className="st-sr-only">Actions</span></th>
                  </tr>
                </thead>
                <tbody>
                  {filteredSites.map((site) => (
                    <Motion key={site.name} {...rowMotion('site', site.name)}>
                      <tr className="st-row rl-row" style={{ cursor: 'pointer', opacity: site.status === 'DOWN_BY_USER' ? 0.72 : undefined }} onClick={() => open(site.name)} {...rowLight}>
                        <td className="st-col-name"><div className="st-name"><StatusChip status={site.status} size={36} /><NameBlock site={site} /></div></td>
                        <td className="st-center"><Transfers site={site} /></td>
                        <td className="st-center"><FreeSlots site={site} /></td>
                        <td className="st-center st-col-credits">{credits(site.name)}</td>
                        <td className="st-center">{rank(site)}</td>
                        <td className="st-right st-col-actions">{actions(site)}</td>
                      </tr>
                    </Motion>
                  ))}
                </tbody>
              </table>
            </ScrollArea>
          )}
        </Card>
      ) : (
        <div className="st-cards">
          {filteredSites.length === 0 ? <Card radius="lg" p="xl" className="vision-card st-cards-empty">{empty}</Card> : filteredSites.map((site) => (
            <Motion key={site.name} {...rowMotion('site', site.name)}>
              <Card radius="md" p="sm" className="vision-card st-card" data-disabled={site.status === 'DOWN_BY_USER' || undefined} style={{ cursor: 'pointer' }} onClick={() => open(site.name)}>
                <Stack gap={10}>
                  <div className="st-card-head"><StatusChip status={site.status} size={32} /><NameBlock site={site} />{credits(site.name)}</div>
                  <div className="st-card-tags"><Transfers site={site} />{rank(site)}</div>
                  <div className="st-card-stats"><FreeSlots site={site} />{actions(site)}</div>
                </Stack>
              </Card>
            </Motion>
          ))}
        </div>
      )}

    <Modal
      opened={addSiteModalOpened}
      onClose={() => setAddSiteModalOpened(false)}
      title="Add New Site"
      centered
      size="md"
    >
      <Stack gap="sm">
        <TextInput
          label="Site Name"
          placeholder="MYSITE"
          value={newSiteName}
          onChange={(e) => setNewSiteName(e.currentTarget.value)}
          required
        />
        <TextInput
          label="Host"
          placeholder="ftp.example.com"
          value={newSiteHost}
          onChange={(e) => setNewSiteHost(e.currentTarget.value)}
          required
        />
        <NumberInput
          label="Port"
          value={newSitePort}
          min={1}
          max={65535}
          onChange={(val) => setNewSitePort(val === '' ? '' : Number(val))}
          required
        />
        <TextInput
          label="Username"
          placeholder="username"
          value={newSiteUsername}
          onChange={(e) => setNewSiteUsername(e.currentTarget.value)}
        />
        <TextInput
          label="Password"
          type="password"
          placeholder="password"
          value={newSitePassword}
          onChange={(e) => setNewSitePassword(e.currentTarget.value)}
        />
        <Switch
          label="Enable SSL/TLS"
          checked={newSiteSsl}
          onChange={(e) => setNewSiteSsl(e.currentTarget.checked)}
        />
      </Stack>

      <Group justify="flex-end" mt="md">
        <Button variant="default" onClick={() => setAddSiteModalOpened(false)}>Cancel</Button>
        <Button
          loading={addSiteMutation.isPending}
          onClick={handleAddSite}
          disabled={!newSiteName.trim() || !newSiteHost.trim() || newSitePort === ''}
        >
          Add Site
        </Button>
      </Group>
    </Modal>

    <Modal
      opened={deleteSiteModalOpened}
      onClose={() => {
        setDeleteSiteModalOpened(false);
        setSiteToDelete(null);
      }}
      title="Confirm Site Deletion"
      centered
    >
      <Stack gap="md">
        <Text>
          Are you sure you want to delete site <Text component="span" fw={700} c="red">{siteToDelete}</Text>?
        </Text>
        <Text size="sm" c="dimmed">
          This will remove the site configuration, speed routes, rules, ranks, and precatcher entries. This action cannot be undone.
        </Text>
        <Group justify="flex-end" mt="md">
          <Button
            variant="default"
            onClick={() => {
              setDeleteSiteModalOpened(false);
              setSiteToDelete(null);
            }}
          >
            Cancel
          </Button>
          <Button
            color="red"
            loading={deleteSiteMutation.isPending}
            onClick={() => {
              if (siteToDelete) {
                deleteSiteMutation.mutate(siteToDelete);
                setDeleteSiteModalOpened(false);
                setSiteToDelete(null);
              }
            }}
          >
            Delete Site
          </Button>
        </Group>
      </Stack>
    </Modal>
  </Stack>
  );
}
