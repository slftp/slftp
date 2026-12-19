import { Alert, Button, Card, Code, Grid, Group, Loader, Paper, ScrollArea, Stack, Text, TextInput, ThemeIcon, Title, Tabs } from '@mantine/core';
import { IconAlertCircle, IconRefresh, IconBook, IconTerminal, IconHelpCircle } from '@tabler/icons-react';
import { useQuery } from '@tanstack/react-query';
import { useEffect, useState } from 'react';
import { apiClient } from '../api/client';
import { useIsFlat } from '../context/ThemeContext';

function parseApiResult<T>(response: any, fallback: T): T {
  let result = response?.data;
  if (response?.data?.result && Array.isArray(response.data.result)) {
    result = response.data.result[0];
  }
  return (result ?? fallback) as T;
}

type Category = 'docs' | 'help';

export function Help() {
  const [activeTab, setActiveTab] = useState<Category>('help');
  const [search, setSearch] = useState('');
  const [selected, setSelected] = useState<string | null>(null);

  const { data: docs, isLoading, error, refetch, isFetching } = useQuery({
    queryKey: ['help-docs', activeTab, search],
    queryFn: async () => {
      const query = search.trim();
      const endpoint = query ? '/ApiHelpService/SearchHelpDocs' : '/ApiHelpService/GetHelpDocs';
      const res = await apiClient.post(endpoint, query 
        ? { Category: activeTab, Query: query } 
        : { Category: activeTab }
      );
      const result = parseApiResult<any>(res, []);
      if (typeof result === 'string') {
        try {
          return JSON.parse(result) as string[];
        } catch {
          return [];
        }
      }
      return Array.isArray(result) ? result.map((name) => String(name)) : [];
    },
    refetchOnWindowFocus: false,
  });

  const { data: content, isLoading: isLoadingContent, error: contentError } = useQuery({
    queryKey: ['help-doc', activeTab, selected],
    queryFn: async () => {
      const res = await apiClient.post('/ApiHelpService/GetHelpDocContent', { 
        Category: activeTab, 
        Name: selected 
      });
      const result = parseApiResult<any>(res, '');
      return typeof result === 'string' ? result : String(result ?? '');
    },
    enabled: !!selected,
    refetchOnWindowFocus: false,
  });

  // Reset selection when tab changes
  useEffect(() => {
    setSelected(null);
    setSearch('');
  }, [activeTab]);

  useEffect(() => {
    if (docs && docs.length > 0) {
      if (!selected || !docs.includes(selected)) {
        setSelected(docs[0]);
      }
    } else if (selected) {
      setSelected(null);
    }
  }, [docs, selected]);

  const displayName = (name: string) => {
    if (activeTab === 'help' && name.endsWith('.txt')) {
      return name.slice(0, -4);
    }
    return name;
  };

  const isFlat = useIsFlat();

  return (
    <Stack className="fade-in">
      <Paper className="vision-card" p="md" radius="md">
        <Group justify="space-between" align="center">
          <Group gap="sm">
            <ThemeIcon
              size={38}
              radius="md"
              variant={isFlat ? 'light' : 'gradient'}
              gradient={{ from: 'blue', to: 'cyan', deg: 135 }}
              className={isFlat ? undefined : 'glow-primary'}
            >
              <IconHelpCircle size={22} />
            </ThemeIcon>
            <Title order={3} className={isFlat ? undefined : 'gradient-text'}>Help</Title>
          </Group>
          <Button
            className="hover-lift glow-btn"
            leftSection={<IconRefresh size="1rem" />}
            onClick={() => refetch()}
            loading={isFetching}
            variant="light"
          >
            Refresh
          </Button>
        </Group>
      </Paper>

      <Paper className="vision-card no-lift" p="sm" radius="md">
        <Tabs variant="pills" classNames={{ tab: 'pill-tab', list: 'pill-tab-list' }} color="blue" value={activeTab} onChange={(v) => setActiveTab(v as Category)}>
          <Tabs.List>
            <Tabs.Tab value="help" leftSection={<IconTerminal size="1rem" />}>
              Help
            </Tabs.Tab>
            <Tabs.Tab value="docs" leftSection={<IconBook size="1rem" />}>
              Docs
            </Tabs.Tab>
          </Tabs.List>
        </Tabs>
      </Paper>

      <Group justify="space-between">
        <TextInput
          placeholder={activeTab === 'help' ? "Search commands..." : "Search docs..."}
          value={search}
          onChange={(e) => setSearch(e.currentTarget.value)}
          style={{ width: 320 }}
        />
        <Text size="xs" c="dimmed">{docs?.length || 0} files</Text>
      </Group>

      {error && (
        <Alert icon={<IconAlertCircle size="1rem" />} title="Error" color="red">
          {(error as any)?.message || 'Failed to load help documents'}
        </Alert>
      )}

      <Grid gutter="md">
        <Grid.Col span={{ base: 12, md: 2 }}>
          <Card
            className="vision-card no-lift"
            radius="md"
            p="xs"
            style={{ height: 'calc(100vh - 260px)', maxWidth: 240, minWidth: 200 }}
          >
            {isLoading ? (
              <Group justify="center" p="md"><Loader size="md" /></Group>
            ) : (
              <ScrollArea h="100%">
                <Stack gap={4}>
                  {(docs || []).map((name) => (
                    <Button
                      key={name}
                      variant={name === selected ? 'light' : 'subtle'}
                      onClick={() => setSelected(name)}
                      fullWidth
                      size="xs"
                      style={{ justifyContent: 'flex-start', whiteSpace: 'nowrap' }}
                    >
                      {displayName(name)}
                    </Button>
                  ))}
                  {(docs || []).length === 0 && (
                    <Text size="sm" c="dimmed" ta="center" p="md">No documents found.</Text>
                  )}
                </Stack>
              </ScrollArea>
            )}
          </Card>
        </Grid.Col>
        <Grid.Col span={{ base: 12, md: 9 }}>
          <Card className="vision-card no-lift" radius="md" p="sm" style={{ height: 'calc(100vh - 260px)' }}>
            {contentError && (
              <Alert icon={<IconAlertCircle size="1rem" />} title="Error" color="red" mb="sm">
                {(contentError as any)?.message || 'Failed to load document'}
              </Alert>
            )}
            {!selected && (
              <Text c="dimmed" ta="center" mt="xl">Select a document to view.</Text>
            )}
            {selected && (
              <Stack gap="xs" style={{ height: '100%' }}>
                <Title order={5}>{displayName(selected)}</Title>
                <ScrollArea h="100%">
                  <Code block style={{ fontSize: '0.75rem' }}>
                    {isLoadingContent ? 'Loading...' : (content || 'No content.')}
                  </Code>
                </ScrollArea>
              </Stack>
            )}
          </Card>
        </Grid.Col>
      </Grid>
    </Stack>
  );
}
