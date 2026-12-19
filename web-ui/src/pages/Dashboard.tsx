import {
  Badge,
  Button,
  Menu,
  Card,
  Text,
  Title,
  Group,
  ThemeIcon,
  Center,
  Stack,
  Loader,
  Alert,
  Table,
  ScrollArea,
  Modal,
  Progress,
  Tooltip,
  Box,
  Grid,
  Anchor,
} from '@mantine/core';
import {
  IconClock,
  IconAlertCircle,
  IconRocket,
  IconInfoCircle,
  IconAlertTriangle,
  IconServer,
  IconActivity,
  IconChevronDown,
  IconFolderBolt,
  IconGauge,
  IconRoute,
  IconBrandGitlab,
} from '@tabler/icons-react';
import { useQuery } from '@tanstack/react-query';
import { Link, useNavigate } from 'react-router-dom';
import { apiClient } from '../api/client';
import type { SystemStatus, IssuesSummary } from '../api/client';
import { commitsBehind, gitlabCommitsQuery, parseRunningCommit } from '../api/gitlabClient';
import { useMemo, useState, type ReactNode } from 'react';
import { DashCard } from '../components/DashCard';
import { PageHeader } from '../components/PageHeader';
import { useTheme } from '../context/ThemeContext';
import { MetricHistory } from '../components/MetricHistory';
import { RouteActivity } from '../components/RouteActivity';
import { LiveNumber } from '../components/motion/LiveNumber';
import { CountUp } from './_dashboard/CountUp';
import { SiteActivityStrip } from './_dashboard/SiteActivityStrip';
import type { CountUpIntro } from './_dashboard/countUp';
import { fetchSites } from './_sites/fetchSites';
import '../components/palette.css';
import './Dashboard.css';

const HISTORY_WINDOW_MS = 15 * 60 * 1000;

interface StatusSample {
  at: number;
  queueSize: number;
  dirlistRate: number;
  load: number | undefined;
}

interface ReleaseInfo {
  ReleaseName: string;
  Section: string;
  Added: number;
  PazoId: number;
  Ready: boolean;
  Stopped: boolean;
  QueueNumber: number;
  Sites: string[];
  DetectedToAddedMs?: number;
  AddedToDirlistMs?: number;
  AddedToFirstTaskMs?: number;
  AddedToLastTaskMs?: number;
}

interface ReleaseSiteDetail {
  SiteName: string;
  Complete: boolean;
  FileCount: number;
  TotalFiles: number;
  FilesRacedByMe: number;
  Percent: number;
  Status: string;
  StartedTime: number;
  CompletedTime: number;
}

interface ReleaseDetails {
  ReleaseName: string;
  Section: string;
  Added: string;
  PazoId: number;
  Ready: boolean;
  Stopped: boolean;
  QueueNumber: number;
  SiteDetails: ReleaseSiteDetail[];
  TotalFiles: number;
  ErrorReason: string;
  DetectedToAddedMs?: number;
  AddedToDirlistMs?: number;
  AddedToFirstTaskMs?: number;
  AddedToLastTaskMs?: number;
}


const pollOptions = [2000, 5000, 10000, 30000];

export function Dashboard() {
  const navigate = useNavigate();
  const { currentTheme } = useTheme();
  const isLight = currentTheme === 'light';
  const [live, setLive] = useState(true);
  const [pollMs, setPollMs] = useState(5000);
  const [selectedPazoId, setSelectedPazoId] = useState<number | null>(null);
  const [modalOpened, setModalOpened] = useState(false);
  const [statusHistory, setStatusHistory] = useState<StatusSample[]>([]);
  // Start of this visit's count-up; later polls show their values directly.
  const [intro] = useState<CountUpIntro>(() => ({ startedAt: performance.now(), begins: new Map() }));
  const { data: sites } = useQuery({
    queryKey: ['sites'],
    queryFn: fetchSites,
    refetchInterval: live ? 30000 : false,
    refetchOnWindowFocus: false,
  });
  const stripSites = useMemo(() => (sites ?? [])
    .filter((site) => site.name.toLowerCase() !== 'slftp')
    .sort((a, b) => a.name.localeCompare(b.name)), [sites]);
  const openRelease = (pazoId: number) => {
    setSelectedPazoId(pazoId);
    setModalOpened(true);
  };

  const { data: gitlabCommits } = useQuery(gitlabCommitsQuery);

  const { data, dataUpdatedAt, isLoading, error, refetch, isFetching } = useQuery({
    queryKey: ['systemStatus'],
    queryFn: async () => {
      const res = await apiClient.post('/ApiSystemService/GetStatus');
      if (res.data && res.data.result && Array.isArray(res.data.result)) {
         return res.data.result[0] as SystemStatus;
      }
      return res.data as SystemStatus;
    },
    refetchInterval: live ? pollMs : false,
    refetchOnWindowFocus: false,
  });

  if (data && dataUpdatedAt > (statusHistory.at(-1)?.at ?? 0)) {
    setStatusHistory([
      ...statusHistory.filter(sample => sample.at >= dataUpdatedAt - HISTORY_WINDOW_MS),
      {
        at: dataUpdatedAt,
        queueSize: data.QueueSize,
        dirlistRate: data.DirlistPerSecond,
        load: data.LoadAvgAvailable ? data.LoadAvgCurrent1 : undefined,
      },
    ]);
  }

  const { data: releasesData, isLoading: releasesLoading } = useQuery({
    queryKey: ['recentReleases'],
    queryFn: async () => {
      const res = await apiClient.post('/ApiSystemService/GetRecentReleases', { Limit: 15 });
      if (res.data && res.data.result && Array.isArray(res.data.result)) {
        const releasesList = res.data.result[0];
        if (releasesList && releasesList.Releases) {
          const releases = (() => {
            if (Array.isArray(releasesList.Releases)) return releasesList.Releases;
            if (typeof releasesList.Releases === 'string') {
              try {
                const parsed = JSON.parse(releasesList.Releases);
                return Array.isArray(parsed) ? parsed : [];
              } catch {
                return [];
              }
            }
            return [];
          })();
          return { releases, total: releasesList.Total };
        }
      }
      return { releases: [], total: 0 };
    },
    refetchInterval: live ? 30000 : false,
    refetchOnWindowFocus: false,
  });

  const { data: issuesSummary } = useQuery({
    queryKey: ['issuesSummary'],
    queryFn: async () => {
      const res = await apiClient.post('/ApiIssuesService/GetSummary', { WindowSeconds: 24 * 3600 });
      if (res.data && res.data.result && Array.isArray(res.data.result)) {
        return res.data.result[0] as IssuesSummary;
      }
      return res.data as IssuesSummary;
    },
    refetchInterval: live ? 30000 : false,
    refetchOnWindowFocus: false,
  });


  const { data: releaseDetails, isLoading: detailsLoading } = useQuery({
    queryKey: ['releaseDetails', selectedPazoId],
    queryFn: async () => {
      if (!selectedPazoId) return null;
      const res = await apiClient.post('/ApiSystemService/GetReleaseDetails', { PazoId: selectedPazoId });
      if (res.data && res.data.result && Array.isArray(res.data.result)) {
        const details = res.data.result[0];
        if (details && details.SiteDetails) {
          const siteDetails = (() => {
            if (Array.isArray(details.SiteDetails)) return details.SiteDetails;
            if (typeof details.SiteDetails === 'string') {
              try {
                const parsed = JSON.parse(details.SiteDetails);
                return Array.isArray(parsed) ? parsed : [];
              } catch {
                return [];
              }
            }
            return [];
          })();
          return { ...details, SiteDetails: siteDetails } as ReleaseDetails;
        }
      }
      return null;
    },
    enabled: selectedPazoId !== null && modalOpened,
  });



  const { visibleSiteDetails, maxSiteFiles } = useMemo(() => {
    const allSites = (releaseDetails?.SiteDetails ?? []).filter((site) =>
      site.SiteName.toLowerCase() !== 'slftp' &&
      site.Status !== 'Not Allowed' &&
      site.Status !== 'Not Allowed (Present)'
    );

    const sortedSites = [...allSites].sort((a, b) => {
      if (a.CompletedTime === 0 && b.CompletedTime === 0) return 0;
      if (a.CompletedTime === 0) return 1;
      if (b.CompletedTime === 0) return -1;
      return a.CompletedTime - b.CompletedTime;
    });

    const maxFiles = sortedSites.reduce((max, site) => Math.max(max, site.FileCount), 0);

    return {
      visibleSiteDetails: sortedSites,
      maxSiteFiles: maxFiles,
    };
  }, [releaseDetails]);

  if (isLoading) return (
    <Center h={300}>
      <Stack align="center" gap="sm">
        <Loader size="lg" color="brand" />
        <Text size="sm" c="dimmed">Loading system status...</Text>
      </Stack>
    </Center>
  );
  
  // Only replace the page when there is nothing to show. With a previous snapshot the
  // page (and its LIVE/PAUSED switch) stays and a retry banner is shown instead.
  if (error && !data) return (
    <Alert 
      icon={<IconAlertCircle size="1.25rem" />} 
      title="Connection Error" 
      color="red"
      radius="lg"
      style={{
        background: 'rgba(255, 77, 77, 0.1)',
        border: '1px solid rgba(255, 77, 77, 0.3)',
      }}
    >
      Could not load data from the slFtp API.
      <br />
      Error: {error.message}
      <br />
      <Button mt="sm" size="compact-sm" variant="light" color="red" loading={isFetching} onClick={() => refetch()}>
        Retry
      </Button>
    </Alert>
  );

  const stats = data!;

  const formatUptime = (seconds: number) => {
    const d = Math.floor(seconds / (3600 * 24));
    const h = Math.floor((seconds % (3600 * 24)) / 3600);
    const m = Math.floor((seconds % 3600) / 60);
    if (d > 0) return `${d}d ${h}h ${m}m`;
    return `${h}h ${m}m`;
  };
  const formatLoadAvg = (avg1: number, avg5: number, avg15: number) =>
    `${avg1.toFixed(2)}, ${avg5.toFixed(2)}, ${avg15.toFixed(2)}`;

  // undefined means "no statement possible" (no SL_REV in the build, GitLab unreachable,
  // or the running commit is too old) - in that case we show nothing.
  const updatesBehind = commitsBehind(gitlabCommits, parseRunningCommit(stats.Version));

  const uptimeStr = formatUptime(stats.Uptime);
  const metric = (value: ReactNode, details?: string) => (
    <>
      <Text fw="var(--fw-heavy)" className="native-kpi-figure">{value}</Text>
      {details && <Text size="xs" c="dimmed" mt={4}>{details}</Text>}
    </>
  );

  return (
    <Stack gap="lg">
      <PageHeader tab="dashboard" title="Dashboard" subtitle="Live slFtp metrics and recent activity" actions={(
        <Group gap={6}>
          <Button
            size="compact-sm"
            variant="light"
            color={live ? 'teal' : 'gray'}
            aria-pressed={live}
            leftSection={<span className="native-live-dot" data-live={live || undefined} aria-hidden="true" />}
            onClick={() => setLive((active) => !active)}
          >
            {live ? 'LIVE' : 'PAUSED'}
          </Button>
          <Menu position="bottom-end">
            <Menu.Target>
              <Button size="compact-sm" variant="default" aria-label="Dashboard refresh interval"
                rightSection={<IconChevronDown size={14} />}>
                {pollMs / 1000}s
              </Button>
            </Menu.Target>
            <Menu.Dropdown>
              {pollOptions.map((option) => (
                <Menu.Item key={option} onClick={() => setPollMs(option)}>
                  {option / 1000}s
                </Menu.Item>
              ))}
            </Menu.Dropdown>
          </Menu>
        </Group>
      )} />

      {error && (
        <Alert
          icon={<IconAlertCircle size="1.25rem" />}
          title="Showing the last known data"
          color="red"
          radius="lg"
        >
          The latest refresh failed: {error.message}
          <br />
          <Button mt="sm" size="compact-sm" variant="light" color="red" loading={isFetching} onClick={() => refetch()}>
            Retry
          </Button>
        </Alert>
      )}

      {/* slftp Update Available */}
      {!!updatesBehind && (
        <Alert
          className="alert-glass-warn"
          icon={<IconBrandGitlab size="1.25rem" />}
          title={`Update available — ${updatesBehind} commit${updatesBehind === 1 ? '' : 's'} behind`}
          radius="lg"
        >
          <Group justify="space-between" align="center" wrap="wrap" gap="sm">
            <Text size="sm">
              Newer commits are available on GitLab. Pull and rebuild to catch up.
            </Text>
            <Anchor component={Link} to="/gitlab" size="sm" fw={600}>
              View commits
            </Anchor>
          </Group>
        </Alert>
      )}

      <div className="dashboard-kpi-grid native-kpi-grid">
        <div className="animate-card">
          <DashCard label="System Version" icon={IconInfoCircle} color="#3b82f6" isLight={isLight}
            onClick={() => navigate('/gitlab')} actionLabel="Open GitLab">
            {metric(stats.Version)}
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '55ms' }}>
          <DashCard label="Active Sites" icon={IconServer} color="#10b981" isLight={isLight} pulse={stats.SitesUp}
            onClick={() => navigate('/sites')} actionLabel="Open Sites"
            alert={stats.SitesDown > 0 ? { tone: 'warn', label: `${stats.SitesDown} offline` } : undefined}>
            {metric(<><CountUp id="sites" value={stats.SitesUp} intro={intro} delayMs={100} /> / {stats.SitesCount}</>, 'Sites online')}
            {stripSites.length > 0 && <SiteActivityStrip sites={stripSites} isLight={isLight} intro={intro} />}
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '110ms' }}>
          <DashCard label="Task Queue" icon={IconActivity} color="#fab005" isLight={isLight} pulse={stats.ActiveTasks}>
            {metric(<LiveNumber value={stats.ActiveTasks} />, `Peak ${stats.QueueSizeMax ?? 0} · Race ${stats.QueueRaceCount ?? 0} · Dir ${stats.QueueDirlistCount ?? 0} · Auto ${stats.QueueAutoCount ?? 0}`)}
            <MetricHistory label="Task queue" compact maxGapMs={pollMs * 3}
              samples={statusHistory.filter(sample => Number.isFinite(sample.queueSize))
                .map(({ at, queueSize }) => ({ at, value: queueSize }))}
              format={(value) => `${value} tasks`} />
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '165ms' }}>
          <DashCard label="Uptime" icon={IconClock} color="#64748b" isLight={isLight}>
            {metric(uptimeStr)}
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '220ms' }}>
          <DashCard label="Issues (24h)" icon={IconAlertTriangle} color="#ec4899" isLight={isLight} pulse={issuesSummary?.Total}
            onClick={() => navigate('/issues')} actionLabel="Open Issues">
            {metric(<LiveNumber value={issuesSummary?.Total} missing="—" />, issuesSummary
              ? `Skip ${issuesSummary.Skip ?? 0} · Missing section ${issuesSummary.MissingSection ?? 0}` : undefined)}
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '275ms' }}>
          <DashCard label="Dirlist Rate" icon={IconFolderBolt} color="#8b5cf6" isLight={isLight}>
            {metric(<LiveNumber value={stats.DirlistPerSecond} format={{ minimumFractionDigits: 1, maximumFractionDigits: 1 }} missing="—" />, stats.NewdirDirlistReaddLoadEnabled
              ? `Listings per second · Readd ${stats.NewdirDirlistReaddEffective ?? 0} ms`
              : 'Listings per second')}
            <MetricHistory label="Directory listings" compact maxGapMs={pollMs * 3}
              samples={statusHistory.filter(sample => Number.isFinite(sample.dirlistRate))
                .map(({ at, dirlistRate }) => ({ at, value: dirlistRate }))}
              format={(value) => `${value.toFixed(1)} dir/s`} />
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '330ms' }}>
          <DashCard label="Recent Activity" icon={IconRoute} color="#12b886" isLight={isLight}
            sourceBadge="slFtp DB" onClick={() => navigate('/races')} actionLabel="Open Races">
            <RouteActivity live={live} />
          </DashCard>
        </div>
        <div className="animate-card" style={{ animationDelay: '385ms' }}>
          <DashCard label="Load Average" icon={IconGauge} color="#fd7e14" isLight={isLight}>
            {stats.LoadAvgAvailable ? (
              <>
                {metric(formatLoadAvg(stats.LoadAvgCurrent1 ?? 0, stats.LoadAvgCurrent5 ?? 0, stats.LoadAvgCurrent15 ?? 0),
                  `1 / 5 / 15 min · Peak ${formatLoadAvg(stats.LoadAvgPeak1 ?? 0, stats.LoadAvgPeak5 ?? 0, stats.LoadAvgPeak15 ?? 0)}`)}
                <MetricHistory label="One-minute load average" compact maxGapMs={pollMs * 3}
                  samples={statusHistory.flatMap(({ at, load }) => load !== undefined ? [{ at, value: load }] : [])}
                  format={(value) => value.toFixed(2)} />
              </>
            ) : metric('—', 'Load average unavailable')}
          </DashCard>
        </div>
      </div>

      {/* Recent Releases Table */}
      <Card
        radius="xl"
        padding="lg"
        style={{
          background: 'var(--gradient-card)',
          backdropFilter: 'blur(10px)',
          border: '1px solid var(--border)',
          boxShadow: 'var(--shadow)',
        }}
      >
        <Group justify="space-between" mb="md">
          <Group gap="sm">
            <ThemeIcon
              size={36}
              radius="lg"
              style={{
                background: 'var(--primary-gradient)',
                boxShadow: 'var(--shadow-sm)',
              }}
            >
              <IconRocket size="1rem" stroke={2} color="white" />
            </ThemeIcon>
            <Box>
              <Title order={5} style={{ color: 'var(--text-primary)', marginBottom: 2 }}>Recent Releases</Title>
              <Text size="xs" c="dimmed">Latest racing activity</Text>
            </Box>
          </Group>
          {releasesData && (
            <Badge
              size="sm"
              radius="md"
              style={{
                background: 'var(--nav-hover-bg)',
                border: '1px solid var(--nav-active-border)',
                color: 'var(--primary-light)',
              }}
            >
              {releasesData.total} total
            </Badge>
          )}
        </Group>

        {releasesLoading ? (
          <Center h={150}>
            <Loader color="brand" size="md" />
          </Center>
        ) : releasesData && releasesData.releases.length > 0 ? (
          <ScrollArea type="auto" offsetScrollbars>
            <div style={{ minWidth: 800 }}>
              <Table 
                style={{ tableLayout: 'fixed' }}
                styles={{
                  thead: {
                    background: 'var(--bg-secondary)',
                  },
                  th: {
                    color: 'var(--text-secondary)',
                    fontWeight: 600,
                    fontSize: '10px',
                    textTransform: 'uppercase',
                    letterSpacing: '0.08em',
                    padding: '10px 12px',
                  },
                  td: {
                    borderBottom: '1px solid var(--border)',
                    padding: '10px 12px',
                  },
                  tr: {
                    transition: 'background-color 0.12s linear',
                    '&:hover': {
                      background: 'var(--table-row-hover)',
                    },
                  },
                }}
              >
                <Table.Thead>
                  <Table.Tr>
                    <Table.Th style={{ width: '35%' }}>Release</Table.Th>
                    <Table.Th style={{ width: '12%' }}>Section</Table.Th>
                    <Table.Th style={{ width: '20%' }}>Sites</Table.Th>
                    <Table.Th style={{ width: '10%' }}>Status</Table.Th>
                    <Table.Th style={{ width: '8%' }}>Queue #</Table.Th>
                  </Table.Tr>
                </Table.Thead>
                <Table.Tbody>
                  {releasesData.releases.map((release: ReleaseInfo, idx: number) => {
                    const visibleSites = (release.Sites ?? []).filter((site) => site.toLowerCase() !== 'slftp');

                    return (
                      <Table.Tr
                        key={release.PazoId || idx}
                        style={{ 
                          cursor: 'pointer',
                          background: idx % 2 === 1 ? 'var(--table-row-odd)' : 'transparent',
                        }}
                        onClick={() => openRelease(release.PazoId)}
                      >
                          <Table.Td>
                            <Tooltip label={release.ReleaseName} position="top-start" withArrow>
                              <Text
                                component="button"
                                type="button"
                                onClick={(event) => {
                                  event.stopPropagation();
                                  openRelease(release.PazoId);
                                }}
                                size="sm"
                                fw={500}
                                style={{ 
                                  fontFamily: 'monospace',
                                  color: 'var(--text-primary)',
                                  background: 'none',
                                  border: 0,
                                  padding: 0,
                                  textAlign: 'left',
                                  cursor: 'pointer',
                                  maxWidth: '100%',
                                }}
                                truncate
                              >
                                {release.ReleaseName}
                              </Text>
                            </Tooltip>
                          </Table.Td>
                          <Table.Td>
                            {!release.Section || release.Section === '' ? (
                              <Badge 
                                color="red" 
                                variant="filled" 
                                size="xs"
                                radius="sm"
                              >
                                NO SECTION
                              </Badge>
                            ) : (
                              <Badge 
                                size="xs" 
                                variant="light"
                                radius="sm"
                                styles={{
                                  root: {
                                    background: 'var(--nav-hover-bg)',
                                    border: '1px solid var(--nav-active-border)',
                                    color: 'var(--primary-light)',
                                  },
                                }}
                              >
                                {release.Section}
                              </Badge>
                            )}
                          </Table.Td>
                          <Table.Td>
                            <Group gap={4} wrap="wrap">
                              {visibleSites.length > 0 ? (
                                visibleSites.slice(0, 4).map((site, i) => (
                                  <Badge 
                                    key={i} 
                                    size="xs" 
                                    variant="light"
                                    radius="sm"
                                    styles={{
                                      root: {
                                        background: 'rgba(34, 197, 94, 0.12)',
                                        border: '1px solid rgba(34, 197, 94, 0.25)',
                                        color: '#22c55e',
                                      },
                                    }}
                                  >
                                    {site}
                                  </Badge>
                                ))
                              ) : (
                                <Text size="xs" c="dimmed">No sites</Text>
                              )}
                              {visibleSites.length > 4 && (
                                <Badge 
                                  size="xs" 
                                  variant="light"
                                  radius="sm"
                                  c="dimmed"
                                >
                                  +{visibleSites.length - 4}
                                </Badge>
                              )}
                            </Group>
                          </Table.Td>
                          <Table.Td>
                            {release.Ready ? (
                              <Badge 
                                size="xs" 
                                radius="sm"
                                style={{
                                  background: 'rgba(0, 255, 136, 0.15)',
                                  border: '1px solid rgba(0, 255, 136, 0.3)',
                                  color: '#00ff88',
                                }}
                              >
                                Ready
                              </Badge>
                            ) : release.Stopped ? (
                              <Badge 
                                size="xs" 
                                radius="sm"
                                style={{
                                  background: 'rgba(255, 77, 77, 0.15)',
                                  border: '1px solid rgba(255, 77, 77, 0.3)',
                                  color: '#ff4d4d',
                                }}
                              >
                                Stopped
                              </Badge>
                            ) : (
                              <Badge 
                                size="xs" 
                                radius="sm"
                                style={{
                                  background: 'rgba(255, 181, 71, 0.15)',
                                  border: '1px solid rgba(255, 181, 71, 0.3)',
                                  color: '#ffb547',
                                }}
                              >
                                Racing
                              </Badge>
                            )}
                          </Table.Td>
                          <Table.Td>
                            <Text size="sm" c="dimmed">#{release.QueueNumber}</Text>
                          </Table.Td>
                      </Table.Tr>
                    );
                  })}
                </Table.Tbody>
              </Table>
            </div>
          </ScrollArea>
        ) : (
          <Center h={120}>
            <Stack align="center" gap="xs">
              <ThemeIcon size={40} radius="xl" color="gray" variant="light">
                <IconRocket size="1.25rem" />
              </ThemeIcon>
              <Text size="sm" c="dimmed">No recent releases</Text>
            </Stack>
          </Center>
        )}
      </Card>

      {/* Release Details Modal */}
      <Modal
        opened={modalOpened}
        onClose={() => {
          setModalOpened(false);
          setSelectedPazoId(null);
        }}
        title={
          <Group gap="sm">
            <ThemeIcon
              size={36}
              radius="lg"
              style={{
                background: 'var(--primary-gradient)',
              }}
            >
              <IconInfoCircle size="1rem" color="white" />
            </ThemeIcon>
            <Box>
              <Title order={5} style={{ marginBottom: 0 }}>Release Details</Title>
              <Text size="xs" c="dimmed">Detailed racing information</Text>
            </Box>
          </Group>
        }
        size="1200px"
        radius="xl"
        styles={{
          content: {
            background: 'var(--bg-secondary)',
            backdropFilter: 'blur(12px)',
            border: '1px solid var(--border)',
          },
          header: {
            background: 'transparent',
            borderBottom: '1px solid var(--border)',
            padding: '16px 24px',
          },
          body: {
            padding: '20px 24px',
          },
        }}
      >
        {detailsLoading ? (
          <Center h={250}>
            <Loader size="md" color="brand" />
          </Center>
        ) : releaseDetails ? (
          <Stack gap="md">
            {/* Release Info Card */}
            <Card
              radius="lg"
              padding="md"
              style={{
                background: 'var(--gradient-card)',
                border: '1px solid var(--border)',
              }}
            >
              <Grid gutter="md">
                <Grid.Col span={{ base: 12, md: 6 }}>
                  <Stack gap={6}>
                    <Group gap="sm" wrap="nowrap">
                      <Text size="xs" c="dimmed" w={70}>Release</Text>
                      <Text 
                        size="sm" 
                        fw={500} 
                        style={{ 
                          fontFamily: 'monospace',
                          color: 'var(--text-primary)',
                        }}
                        truncate
                      >
                        {releaseDetails.ReleaseName}
                      </Text>
                    </Group>
                    <Group gap="sm">
                      <Text size="xs" c="dimmed" w={70}>Section</Text>
                      <Badge
                        size="xs"
                        radius="sm"
                        styles={{
                          root: {
                            background: 'var(--nav-hover-bg)',
                            border: '1px solid var(--nav-active-border)',
                            color: 'var(--primary-light)',
                          },
                        }}
                      >
                        {releaseDetails.Section}
                      </Badge>
                    </Group>
                    <Group gap="sm">
                      <Text size="xs" c="dimmed" w={70}>Total Files</Text>
                      <Text size="sm" fw={500}>{releaseDetails.TotalFiles} files</Text>
                    </Group>
                  </Stack>
                </Grid.Col>
                <Grid.Col span={{ base: 12, md: 6 }}>
                  <Stack gap={6}>
                    <Group gap="sm">
                      <Text size="xs" c="dimmed" w={70}>Status</Text>
                      {releaseDetails.Ready ? (
                        <Badge
                          size="xs"
                          radius="sm"
                          style={{
                            background: 'rgba(0, 255, 136, 0.15)',
                            border: '1px solid rgba(0, 255, 136, 0.3)',
                            color: '#00ff88',
                          }}
                        >
                          Ready
                        </Badge>
                      ) : releaseDetails.Stopped ? (
                        <Badge
                          size="xs"
                          radius="sm"
                          style={{
                            background: 'rgba(255, 77, 77, 0.15)',
                            border: '1px solid rgba(255, 77, 77, 0.3)',
                            color: '#ff4d4d',
                          }}
                        >
                          Stopped
                        </Badge>
                      ) : (
                        <Badge
                          size="xs"
                          radius="sm"
                          style={{
                            background: 'rgba(255, 181, 71, 0.15)',
                            border: '1px solid rgba(255, 181, 71, 0.3)',
                            color: '#ffb547',
                          }}
                        >
                          Racing
                        </Badge>
                      )}
                    </Group>
                    <Group gap="sm">
                      <Text size="xs" c="dimmed" w={70}>Queue #</Text>
                      <Text size="sm">#{releaseDetails.QueueNumber}</Text>
                    </Group>
                    {releaseDetails.Added && (
                      <Group gap="sm">
                        <Text size="xs" c="dimmed" w={70}>Added</Text>
                        <Text size="xs" style={{ fontFamily: 'monospace' }}>
                          {new Date(releaseDetails.Added).toLocaleString()}
                        </Text>
                      </Group>
                    )}
                  </Stack>
                </Grid.Col>
                <Grid.Col span={12}>
                  <Box mt={4} pt={10} style={{ borderTop: '1px solid var(--border)' }}>
                    <Text size="xs" fw={700} mb={8} c="dimmed" style={{ textTransform: 'uppercase' }}>Performance Profiling</Text>
                    <Group gap="xl">
                      <Stack gap={2}>
                        <Text size="xs" c="dimmed">Parsing Delay</Text>
                        <Text size="sm" fw={600} color="blue">{releaseDetails.DetectedToAddedMs} ms</Text>
                        <Text size="10px" c="dimmed">(IRC/FTP Detection → Pazo Created)</Text>
                      </Stack>
                      <Stack gap={2}>
                        <Text size="xs" c="dimmed">Dirlist Delay</Text>
                        <Text size="sm" fw={600} color="orange">{releaseDetails.AddedToDirlistMs} ms</Text>
                        <Text size="10px" c="dimmed">(Pazo Created → First Dirlist Queue)</Text>
                      </Stack>
                      <Stack gap={2}>
                        <Text size="xs" c="dimmed">Reaction Time</Text>
                        <Text size="sm" fw={600} color="cyan">{releaseDetails.AddedToFirstTaskMs || 0} ms</Text>
                        <Text size="10px" c="dimmed">(Pazo Created → First Race Task Queued)</Text>
                      </Stack>
                      <Stack gap={2}>
                        <Text size="xs" c="dimmed">Total Latency</Text>
                        <Text size="sm" fw={700} color="indigo">{(releaseDetails.DetectedToAddedMs || 0) + (releaseDetails.AddedToFirstTaskMs || 0)} ms</Text>
                        <Text size="10px" c="dimmed">(Detection → First Race Task Queued)</Text>
                      </Stack>
                    </Group>
                  </Box>
                </Grid.Col>
              </Grid>
            </Card>

            {/* Sites Table */}
            <Box>
              <Title order={6} mb="sm" style={{ color: 'var(--text-primary)' }}>
                Site Details ({visibleSiteDetails.length} sites)
              </Title>
              
              <Table
                striped
                highlightOnHover
                styles={{
                  thead: {
                    background: 'var(--bg-secondary)',
                  },
                  th: {
                    color: 'var(--text-secondary)',
                    fontWeight: 600,
                    fontSize: '10px',
                    textTransform: 'uppercase',
                    letterSpacing: '0.08em',
                    padding: '10px 12px',
                  },
                  td: {
                    borderBottom: '1px solid var(--border)',
                    padding: '10px 12px',
                  },
                }}
              >
                <Table.Thead>
                  <Table.Tr>
                    <Table.Th>Site</Table.Th>
                    <Table.Th>Files</Table.Th>
                    <Table.Th style={{ width: '25%' }}>Progress</Table.Th>
                    <Table.Th>Status</Table.Th>
                    <Table.Th>Duration</Table.Th>
                  </Table.Tr>
                </Table.Thead>
                <Table.Tbody>
                  {visibleSiteDetails.map((site, idx) => {
                    const progress = site.Complete ? 100 : maxSiteFiles > 0 ? (site.FileCount / maxSiteFiles) * 100 : 0;

                    return (
                      <Table.Tr key={idx}>
                        <Table.Td>
                          <Text fw={500} size="sm">{site.SiteName}</Text>
                        </Table.Td>
                        <Table.Td>
                          <Stack gap={2}>
                            {site.Complete ? (
                              <Badge
                                size="xs"
                                radius="sm"
                                styles={{
                                  root: {
                                    background: 'rgba(0, 255, 136, 0.15)',
                                    border: '1px solid rgba(0, 255, 136, 0.3)',
                                    color: '#00ff88',
                                  },
                                }}
                              >
                                {site.FileCount} files
                              </Badge>
                            ) : (
                              <Text size="xs">
                                {site.FileCount} / {maxSiteFiles}
                              </Text>
                            )}
                            {site.FilesRacedByMe > 0 && (
                              <Text size="11px" c="var(--primary-light)" fw={500}>
                                {site.FilesRacedByMe} uploaded
                              </Text>
                            )}
                          </Stack>
                        </Table.Td>
                        <Table.Td>
                          <Stack gap={4}>
                            <Progress
                              value={progress}
                              size="xs"
                              radius="xl"
                              styles={{
                                root: {
                                  background: 'rgba(255, 255, 255, 0.08)',
                                },
                                section: {
                                  background: site.Complete 
                                    ? '#00ff88' 
                                    : site.FileCount === 0 
                                      ? 'var(--text-muted)' 
                                      : 'var(--primary-gradient)',
                                },
                              }}
                            />
                            <Text size="11px" c="dimmed" ta="right">
                              {progress.toFixed(0)}%
                            </Text>
                          </Stack>
                        </Table.Td>
                        <Table.Td>
                          <Badge
                            size="xs"
                            radius="sm"
                            styles={{
                              root: {
                                background: site.Complete
                                  ? 'rgba(0, 255, 136, 0.15)'
                                  : site.Status.includes('Not Allowed')
                                    ? 'rgba(255, 77, 77, 0.15)'
                                    : site.Status === 'Pre'
                                      ? 'var(--nav-hover-bg)'
                                      : 'rgba(112, 126, 174, 0.15)',
                                border: site.Complete
                                  ? '1px solid rgba(0, 255, 136, 0.3)'
                                  : site.Status.includes('Not Allowed')
                                    ? '1px solid rgba(255, 77, 77, 0.3)'
                                    : site.Status === 'Pre'
                                      ? '1px solid var(--nav-active-border)'
                                      : '1px solid rgba(112, 126, 174, 0.3)',
                                color: site.Complete
                                  ? '#00ff88'
                                  : site.Status.includes('Not Allowed')
                                    ? '#ff4d4d'
                                    : site.Status === 'Pre'
                                      ? 'var(--primary-light)'
                                      : 'var(--text-secondary)',
                              },
                            }}
                          >
                            {site.Status}
                          </Badge>
                        </Table.Td>
                        <Table.Td>
                          {site.StartedTime > 0 && site.CompletedTime > 0 ? (
                            <Text size="xs" fw={500} style={{ fontFamily: 'monospace' }}>
                              {((site.CompletedTime - site.StartedTime) / 1000).toFixed(2)}s
                            </Text>
                          ) : (
                            <Text size="xs" c="dimmed">-</Text>
                          )}
                        </Table.Td>
                      </Table.Tr>
                    );
                  })}
                </Table.Tbody>
              </Table>
            </Box>
          </Stack>
        ) : (
          <Center h={150}>
            <Text size="sm" c="dimmed">No details available</Text>
          </Center>
        )}
      </Modal>

    </Stack>
  );
}
