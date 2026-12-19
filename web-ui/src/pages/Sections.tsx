import { PageHeader } from '../components/PageHeader';
import { Divider, Paper, Stack, Tabs } from '@mantine/core';
import { IconFolders, IconSettings } from '@tabler/icons-react';
import { useState } from 'react';
import { SectionDirectories } from '../components/SectionDirectories';
import { PrecatcherConfigEditor } from '../components/PrecatcherConfigEditor';

export function Sections() {
  const [activeTab, setActiveTab] = useState<string>('directories');

  return (
    <Stack gap="md" className="fade-in">
      <PageHeader tab="sections" title="Sections" />
      <Paper className="vision-card no-lift" p="sm" radius="md">
      <Tabs variant="pills" classNames={{ tab: 'pill-tab', list: 'pill-tab-list' }} color="blue" value={activeTab} onChange={(value) => setActiveTab(value || 'directories')}>
        <Tabs.List>
          <Tabs.Tab value="directories" leftSection={<IconFolders size="1rem" />}>
            Directories
          </Tabs.Tab>
          <Tabs.Tab value="config" leftSection={<IconSettings size="1rem" />}>
            Precatcher Config
          </Tabs.Tab>
        </Tabs.List>

        <Divider mt="xs" mb="md" />

        <Tabs.Panel value="directories" pt="md">
          <SectionDirectories />
        </Tabs.Panel>

        <Tabs.Panel value="config" pt="md">
          <PrecatcherConfigEditor />
        </Tabs.Panel>
      </Tabs>
      </Paper>
    </Stack>
  );
}
