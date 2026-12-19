import { useState } from 'react';
import { Divider, Group, Paper, Stack, Tabs, ThemeIcon, Title } from '@mantine/core';
import { IconMovie, IconDeviceTv, IconDatabase } from '@tabler/icons-react';
import { useIsFlat } from '../context/ThemeContext';
import { Imdb } from './Imdb';
import { TV } from './TV';

export function Databases() {
  const [activeTab, setActiveTab] = useState<string | null>('imdb');
  const isFlat = useIsFlat();

  return (
    <Stack gap="md" className="fade-in">
      <Paper className="vision-card" p="md" radius="md">
        <Group gap="sm">
          <ThemeIcon
            size={38}
            radius="md"
            variant={isFlat ? 'light' : 'gradient'}
            gradient={{ from: 'blue', to: 'cyan', deg: 135 }}
            className={isFlat ? undefined : 'glow-primary'}
          >
            <IconDatabase size={22} />
          </ThemeIcon>
          <Title order={3} className={isFlat ? undefined : 'gradient-text'}>Databases</Title>
        </Group>
      </Paper>

      <Paper className="vision-card no-lift" p="sm" radius="md">
        <Tabs variant="pills" classNames={{ tab: 'pill-tab', list: 'pill-tab-list' }} color="blue" value={activeTab} onChange={setActiveTab}>
          <Tabs.List>
            <Tabs.Tab value="imdb" leftSection={<IconMovie size={16} />}>
              IMDB
            </Tabs.Tab>
            <Tabs.Tab value="tv" leftSection={<IconDeviceTv size={16} />}>
              TV
            </Tabs.Tab>
          </Tabs.List>

          <Divider mt="xs" mb="md" />

          <Tabs.Panel value="imdb" pt="md">
            <Imdb />
          </Tabs.Panel>

          <Tabs.Panel value="tv" pt="md">
            <TV />
          </Tabs.Panel>
        </Tabs>
      </Paper>
    </Stack>
  );
}
