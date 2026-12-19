import type { CSSProperties, ReactNode } from 'react';
import { Group, Text, Title } from '@mantine/core';
import { useIsMono } from '../context/ThemeContext';
import { workspaceTabs, type WorkspaceTab } from './workspaceTabs';
import classes from './PageHeader.module.css';

// Shared heading for the native workspace pages: the icon chip and rule
// use the colour of the active tab. One markup for every
// style; the difference lives in PageHeader.module.css (Vision adds glow, the
// flat themes stay plain). The header is static, so it needs no reduced-motion
// handling. Dark and Light are neutral (muted chip and label); Graphite and
// Vision use the tab colour.
export function PageHeader({ tab, title, subtitle, titleAddon, actions }: {
  tab: WorkspaceTab;
  title: ReactNode;
  subtitle?: ReactNode;
  // Small inline extras next to the title (info badges, counters).
  titleAddon?: ReactNode;
  // Controls on the right; they wrap below the title on narrow screens.
  actions?: ReactNode;
}) {
  const mono = useIsMono();
  const { icon: Icon, color } = workspaceTabs.find(({ id }) => id === tab)!;

  return (
    <div
      className={classes.root}
      style={(mono ? {
        '--ph-color': 'var(--text-muted)',
        '--ph-text': 'var(--text-secondary)',
      } : {
        '--ph-color': `var(--mantine-color-${color}-6)`,
        '--ph-text': `var(--mantine-color-${color}-4)`,
      }) as CSSProperties}
    >
      <Group justify="space-between" align="center" wrap="wrap" gap="sm">
        <Group gap="md" wrap="nowrap" align="center" className={classes.main}>
          <span className={classes.chip} aria-hidden="true">
            <Icon size={21} stroke={1.9} />
          </span>
          <div className={classes.text}>
            <Group gap="sm" align="center" wrap="wrap" style={{ rowGap: 2 }}>
              <Title order={1} className={classes.title}>{title}</Title>
              {titleAddon}
            </Group>
            {subtitle && <Text component="div" size="xs" c="dimmed" className={classes.subtitle}>{subtitle}</Text>}
          </div>
        </Group>
        {actions}
      </Group>
      <div className={classes.rule} aria-hidden="true" />
    </div>
  );
}
