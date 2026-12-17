import { IconActivity, IconChartBar, IconDashboard, IconFolders, IconRoute, IconServer } from '@tabler/icons-react';

export const workspaceTabs = [
  { id: 'dashboard', label: 'Dashboard', icon: IconDashboard, color: 'blue', to: '/' },
  { id: 'sites', label: 'Sites', icon: IconServer, color: 'green', to: '/sites' },
  { id: 'stats', label: 'Statistics', icon: IconChartBar, color: 'yellow', to: '/stats' },
  { id: 'races', label: 'Races', icon: IconActivity, color: 'violet', to: '/races' },
  { id: 'sections', label: 'Sections', icon: IconFolders, color: 'teal', to: '/sections' },
  { id: 'routes', label: 'Routes', icon: IconRoute, color: 'orange', to: '/routes' },
] as const;

export type WorkspaceTab = typeof workspaceTabs[number]['id'];
