import { AppShell, Burger, Group, NavLink, Title, Avatar, Box, ScrollArea, Divider } from '@mantine/core';
import { useDisclosure } from '@mantine/hooks';
import { useQuery } from '@tanstack/react-query';
import {
  IconDashboard,
  IconServer,
  IconChartBar,
  IconRoute,
  IconActivity,
  IconFolders,
  IconMessage2,
  IconLogout,
  IconFilter,
  IconFileText,
  IconAlertTriangle,
  IconFlask,
  IconFolder,
  IconDatabase,
  IconTransfer,
  IconBrandGitlab,
} from '@tabler/icons-react';
import { useNavigate, useLocation, Outlet, Link } from 'react-router-dom';
import { clearApiToken } from '../api/client';
import { isCbftpEnabled } from '../api/cbftpClient';
import { AutoSwitch } from './AutoSwitch';
import { WorkspaceTabBar } from './WorkspaceTabBar';
import { Motion } from './motion/Motion';
import { LOCAL_MOTION } from './motion/useFancyMotion';
import { workspaceTabs } from './workspaceTabs';
import { ThemeSwitcher } from './ThemeSwitcher';
import { useState, useEffect, type CSSProperties, type ReactNode } from 'react';
import { useIsFlat } from '../context/ThemeContext';

interface NavItem {
  icon: typeof IconDashboard;
  label: string;
  to: string;
  color: string;
}

export function Layout() {
  const [opened, { toggle, close }] = useDisclosure();
  // Flat themes: the plain shell (neutral surfaces from index.css, accent on
  // the active item). Vision: glass header and sidebar, a colour per page.
  const flat = useIsFlat();
  const navigate = useNavigate();
  const location = useLocation();
  const workspaceTab = workspaceTabs.find(({ to }) => location.pathname === to || location.pathname.startsWith(to + "/"));
  const [scrolled, setScrolled] = useState(false);
  const { data: cbftpEnabled } = useQuery({
    queryKey: ['cbftp-enabled'],
    queryFn: isCbftpEnabled,
    staleTime: 5 * 60 * 1000,
    retry: false,
  });

  useEffect(() => {
    let ticking = false;
    let rafId = 0;
    let isMounted = true;

    const handleScroll = () => {
      if (ticking || !isMounted) return;
      ticking = true;

      rafId = window.requestAnimationFrame(() => {
        if (!isMounted) return;
        const isScrolled = window.scrollY > 20;
        setScrolled((prev) => (prev === isScrolled ? prev : isScrolled));
        ticking = false;
      });
    };

    window.addEventListener('scroll', handleScroll, { passive: true });
    handleScroll();

    return () => {
      isMounted = false;
      if (rafId !== 0) {
        window.cancelAnimationFrame(rafId);
      }
      window.removeEventListener('scroll', handleScroll);
    };
  }, []);

  const navItemsBase: NavItem[] = [
    { icon: IconDashboard, label: 'Dashboard', to: '/', color: '#4318ff' },
    { icon: IconActivity, label: 'Races', to: '/races', color: '#00ff88' },
    { icon: IconServer, label: 'Sites', to: '/sites', color: '#00d4ff' },
    { icon: IconRoute, label: 'Routes', to: '/routes', color: '#7b2cbf' },
    { icon: IconFilter, label: 'Rules', to: '/rules', color: '#ff6b6b' },
    { icon: IconFolders, label: 'Sections', to: '/sections', color: '#00ff88' },
    { icon: IconFolder, label: 'Browser', to: '/browser', color: '#feca57' },
    { icon: IconMessage2, label: 'IRC', to: '/irc', color: '#9b59b6' },
    { icon: IconChartBar, label: 'Stats', to: '/stats', color: '#e67e22' },
    { icon: IconDatabase, label: 'Databases', to: '/databases', color: '#3498db' },
    { icon: IconFileText, label: 'Logs', to: '/logs', color: '#95a5a6' },
    { icon: IconAlertTriangle, label: 'Issues', to: '/issues', color: '#e74c3c' },
    { icon: IconFlask, label: 'Tools', to: '/tools', color: '#1abc9c' },
    { icon: IconBrandGitlab, label: 'GitLab', to: '/gitlab', color: '#fc6d26' },
    ...(cbftpEnabled ? [{ icon: IconTransfer, label: 'cbftp', to: '/cbftp', color: '#00d4ff' }] : []),
  ];

  const dashboardItem = navItemsBase.find((item) => item.to === '/');
  const sortedNavItems = navItemsBase
    .filter((item) => item.to !== '/')
    .slice()
    .sort((a, b) => a.label.localeCompare(b.label, 'en', { sensitivity: 'base' }));
  const navItems = dashboardItem ? [dashboardItem, ...sortedNavItems] : sortedNavItems;

  const handleLogout = () => {
    clearApiToken();
    navigate('/login');
  };

  const isActive = (to: string) => {
    if (to === '/') {
      return location.pathname === '/';
    }
    return location.pathname.startsWith(to);
  };

  return (
    <AppShell
      // One geometry for every theme, so switching themes never moves the page.
      header={{ height: 52 }}
      navbar={{
        width: 240,
        breakpoint: 'sm',
        collapsed: { mobile: !opened },
      }}
      padding={24}
    >
      {/* Header */}
      <AppShell.Header
        style={flat ? undefined : {
          background: scrolled ? 'var(--gradient-header)' : 'var(--gradient-main)',
          backdropFilter: 'blur(10px)',
          borderBottom: '1px solid var(--border)',
          boxShadow: scrolled ? 'var(--shadow)' : 'none',
          transition: 'background-color 0.2s ease, box-shadow 0.2s ease',
        }}
      >
        {/* One row at every width: the brand name gives way (index.css,
            .app-brand-name), the controls on the right never wrap below the header. */}
        <Group h="100%" px="md" justify="space-between" wrap="nowrap">
          <Group gap="sm" wrap="nowrap" miw={0}>
            <Burger
              opened={opened}
              onClick={toggle}
              aria-label={opened ? 'Close navigation' : 'Open navigation'}
              hiddenFrom="sm"
              size="sm"
              color="var(--app-burger-color)"
            />
            <Group gap="xs" wrap="nowrap" miw={0}>
              {flat ? (
                <>
                  <Avatar src="/slftp.png" alt="Soulless FTP" size={24} radius="xl" />
                  <Title order={5} className="app-brand-name" style={{ color: 'var(--text-primary)', margin: 0, lineHeight: 1.2, fontWeight: 600 }}>
                    Soulless FTP
                  </Title>
                </>
              ) : (
                <>
                  <Avatar
                    src="/slftp.png"
                    alt="Soulless FTP"
                    size={28}
                    radius="xl"
                    style={{
                      boxShadow: 'var(--shadow-glow)',
                    }}
                  />
                  <Title
                    order={5}
                    className="app-brand-name"
                    style={{
                      background: 'linear-gradient(135deg, var(--text-gradient-start) 0%, var(--text-gradient-end) 100%)',
                      WebkitBackgroundClip: 'text',
                      WebkitTextFillColor: 'transparent',
                      margin: 0,
                      lineHeight: 1.2,
                    }}
                  >
                    Soulless FTP
                  </Title>
                </>
              )}
            </Group>
          </Group>

          <Group gap="sm" wrap="nowrap" style={{ flexShrink: 0 }}>
            <ThemeSwitcher />
            <AutoSwitch />
          </Group>
        </Group>
      </AppShell.Header>

      {/* Sidebar */}
      <AppShell.Navbar
        style={flat ? undefined : {
          background: 'var(--gradient-main)',
          backdropFilter: 'blur(10px)',
          borderRight: '1px solid var(--border)',
        }}
      >
        <ScrollArea h="100%" type="never" scrollbarSize={0}>
          <Box p="sm">
            <Stack gap={2}>
              {navItems.map((item, index) => {
                const active = isActive(item.to);
                return (
                  <NavLink
                    key={item.label}
                    // A real link: reachable by keyboard, opens in a new tab on
                    // middle or Ctrl click.
                    component={Link}
                    to={item.to}
                    aria-current={active ? "page" : undefined}
                    active={active}
                    label={item.label}
                    // The inline background below hides Mantine's own hover, so
                    // inactive items take it from .hv-bg (index.css, vision.css).
                    className={active ? undefined : 'hv-bg'}
                    leftSection={flat ? (
                      <item.icon
                        size={16}
                        stroke={1.5}
                        style={{ color: active ? 'var(--accent)' : 'var(--text-muted)' }}
                      />
                    ) : (
                      <item.icon
                        size="1rem"
                        stroke={active ? 2.5 : 1.5}
                        color={active ? item.color : 'var(--nav-label-inactive)'}
                      />
                    )}
                    onClick={close}
                    styles={flat ? {
                      root: {
                        borderRadius: '8px',
                        padding: '7px 10px',
                        background: active ? 'var(--bg-active)' : 'transparent',
                        boxShadow: active ? 'inset 0 0 0 1px var(--border-strong)' : 'none',
                      },
                      label: {
                        color: active ? 'var(--text-primary)' : 'var(--text-secondary)',
                        fontWeight: active ? 500 : 400,
                        fontSize: '0.875rem',
                      },
                    } : {
                      root: {
                        order: index,
                        borderRadius: '8px',
                        padding: '7px 10px',
                        background: active
                          ? `linear-gradient(135deg, ${item.color}20 0%, ${item.color}10 100%)`
                          : 'transparent',
                        border: active ? `1px solid ${item.color}40` : '1px solid transparent',
                        boxShadow: active ? `0 0 8px ${item.color}12` : 'none',
                        transition: 'background-color 0.2s ease, border-color 0.2s ease, box-shadow 0.2s ease',
                      },
                      label: {
                        color: active ? 'var(--nav-label-active)' : 'var(--nav-label-inactive)',
                        fontWeight: active ? 600 : 500,
                        fontSize: '0.875rem',
                      },
                    }}
                  />
                );
              })}
            </Stack>

            {/* Logout Button */}
            <Box mt="sm">
              <Divider my="sm" style={{ borderColor: flat ? 'var(--border)' : 'rgba(255, 255, 255, 0.04)' }} />
              <NavLink
                component="button"
                type="button"
                label="Logout"
                // Vision: as calm as the other entries; it turns red only under
                // the pointer or keyboard focus (.nav-logout in vision.css), where
                // it says what the click does. A red entry at rest read as an alarm.
                leftSection={flat
                  ? <IconLogout size={16} stroke={1.5} style={{ color: 'var(--text-muted)' }} />
                  : <IconLogout size="1rem" stroke={1.5} style={{ color: 'var(--logout-tone, var(--nav-label-inactive))', transition: 'color 0.2s ease' }} />}
                onClick={handleLogout}
                className={flat ? 'hv-bg' : 'hv-bg nav-logout'}
                style={flat ? undefined : { '--hv-bg': 'rgba(255, 77, 77, 0.1)' } as CSSProperties}
                styles={flat ? {
                  root: {
                    borderRadius: '8px',
                    padding: '7px 10px',
                  },
                  label: {
                    color: 'var(--text-secondary)',
                    fontSize: '0.875rem',
                  },
                } : {
                  root: {
                    borderRadius: '8px',
                    padding: '7px 10px',
                    background: 'transparent',
                    border: '1px solid var(--logout-edge, transparent)',
                    transition: 'background-color 0.2s ease, border-color 0.2s ease',
                  },
                  label: {
                    color: 'var(--logout-tone, var(--nav-label-inactive))',
                    fontWeight: 500,
                    fontSize: '0.875rem',
                    transition: 'color 0.2s ease',
                  },
                }}
              />
            </Box>
          </Box>
        </ScrollArea>
      </AppShell.Navbar>

      {/* Main Content */}
      <AppShell.Main>
        {/* One structure for all pages, so the page boundary stays mounted and
            every navigation animates (Vision). */}
        <Box className={workspaceTab ? 'workspace-enter' : undefined} style={{ minWidth: 0 }}>
          {workspaceTab && (
            <WorkspaceTabBar tabs={workspaceTabs} activeTab={workspaceTab.id} onChange={(id) => {
              const next = workspaceTabs.find((tab) => tab.id === id);
              // the active tab leads back to its start page when a sub-page is open
              if (next && (id !== workspaceTab.id || location.pathname !== next.to)) navigate(next.to);
            }} />
          )}
          <div {...(workspaceTab && { role: 'tabpanel', id: `workspace-tabs-panel-${workspaceTab.id}`, 'aria-labelledby': `workspace-tabs-tab-${workspaceTab.id}` })}>
            <Motion name="page-content" default="none" update={{ [LOCAL_MOTION]: 'none', default: 'cb-page' }}>
              <div>
                <Outlet />
              </div>
            </Motion>
          </div>
        </Box>
      </AppShell.Main>
    </AppShell>
  );
}

function Stack({ children, gap = 0 }: { children: ReactNode; gap?: number }) {
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: `${gap}px` }}>
      {children}
    </div>
  );
}
