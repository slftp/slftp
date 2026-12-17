import { Tabs, Title, Container, Text, Alert, Loader, Center } from '@mantine/core';
import { IconServer, IconFolders, IconTrophy, IconArrowsLeftRight, IconTerminal, IconInfoCircle, IconAlertCircle, IconUsers } from '@tabler/icons-react';
import { useState } from 'react';
import { useQuery } from '@tanstack/react-query';
import { isCbftpEnabled } from '../../api/cbftpClient';
import { Sites } from './Sites';
import { Sections } from './Sections';
import { SpreadJobs } from './SpreadJobs';
import { TransferJobs } from './TransferJobs';
import { RawCommands } from './RawCommands';
import { Info } from './Info';
import { AffilSync } from './AffilSync';

const projectNote = "This optional integration connects to cbftp. For information about the separate slcbftp project, contact DEADC0DE.";

export function Cbftp() {
  const [activeTab, setActiveTab] = useState<string | null>('sites');

  const { data: enabled, isLoading } = useQuery({
    queryKey: ['cbftp-enabled'],
    queryFn: isCbftpEnabled,
    staleTime: 5 * 60 * 1000,
    retry: false,
  });

  if (isLoading) {
    return (
      <Container fluid>
        <Center h={200}>
          <Loader />
        </Center>
      </Container>
    );
  }

  if (!enabled) {
    return (
      <Container fluid>
        <Title order={2} mb="md">cbftp Integration</Title>
        <Alert icon={<IconAlertCircle size="1rem" />} title="cbftp Disabled" color="yellow">
          In native mode, slFtp runs its own FTP transfers.
        </Alert>
        <Text size="sm" c="dimmed" mt="md">{projectNote}</Text>
      </Container>
    );
  }

  return (
    <Container fluid>
      <Title order={2} mb="md">cbftp Integration</Title>
      <Text size="sm" c="dimmed" mb="md">
        {projectNote}
      </Text>
      
      <Tabs value={activeTab} onChange={setActiveTab}>
        <Tabs.List>
          <Tabs.Tab value="sites" leftSection={<IconServer size="0.8rem" />}>Sites</Tabs.Tab>
          <Tabs.Tab value="sections" leftSection={<IconFolders size="0.8rem" />}>Sections</Tabs.Tab>
          <Tabs.Tab value="spreadjobs" leftSection={<IconTrophy size="0.8rem" />}>Spread Jobs</Tabs.Tab>
          <Tabs.Tab value="transferjobs" leftSection={<IconArrowsLeftRight size="0.8rem" />}>Transfer Jobs</Tabs.Tab>
          <Tabs.Tab value="raw" leftSection={<IconTerminal size="0.8rem" />}>Raw Commands</Tabs.Tab>
          <Tabs.Tab value="affilsync" leftSection={<IconUsers size="0.8rem" />}>Affil Sync</Tabs.Tab>
          <Tabs.Tab value="info" leftSection={<IconInfoCircle size="0.8rem" />}>Info</Tabs.Tab>
        </Tabs.List>

        <Tabs.Panel value="sites" pt="xs">
          <Sites />
        </Tabs.Panel>

        <Tabs.Panel value="sections" pt="xs">
          <Sections />
        </Tabs.Panel>

        <Tabs.Panel value="spreadjobs" pt="xs">
          <SpreadJobs />
        </Tabs.Panel>

        <Tabs.Panel value="transferjobs" pt="xs">
          <TransferJobs />
        </Tabs.Panel>

        <Tabs.Panel value="raw" pt="xs">
          <RawCommands />
        </Tabs.Panel>

        <Tabs.Panel value="affilsync" pt="xs">
          <AffilSync />
        </Tabs.Panel>

        <Tabs.Panel value="info" pt="xs">
          <Info />
        </Tabs.Panel>
      </Tabs>
    </Container>
  );
}
