import { Alert, Badge, Button, Card, Center, Checkbox, UnstyledButton, Group, Loader, ScrollArea, Stack, Text, Textarea, TextInput, Title } from '@mantine/core';
import { useMutation } from '@tanstack/react-query';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { notifications } from '@mantine/notifications';
import { apiClient } from '../api/client';

type ConfigError = { line: number; message: string };

type MappingRule = {
  line: number;
  orig: string;
  newSection: string;
  re: RegExp | null;
};

type MappingSimResult = {
  finalSection: string;
  chain: MappingRule[];
  loopError: boolean;
};

const wildcardToRegExp = (mask: string): RegExp | null => {
  let body = '';
  for (let i = 0; i < mask.length; i++) {
    const c = mask[i];
    if (c === '*') body += '[\\s\\S]*';
    else if (c === '?') body += '[\\s\\S]';
    else if (c === '[') {
      const close = mask.indexOf(']', i + 1);
      if (close === -1) {
        body += '\\[';
      } else {
        let set = mask.slice(i + 1, close);
        let negate = false;
        if (set.startsWith('!')) {
          negate = true;
          set = set.slice(1);
        }
        body += `[${negate ? '^' : ''}${set.replace(/\\/g, '\\\\')}]`;
        i = close;
      }
    } else if ('.+^$()|{}\\/'.includes(c)) body += `\\${c}`;
    else body += c;
  }
  try {
    return new RegExp(`^${body}$`, 'i');
  } catch {
    return null;
  }
};

const parseMappingRules = (lines: string[]): MappingRule[] => {
  const rules: MappingRule[] = [];
  // Mirrors ProcessConfigLine in precatcher.pas: only an exact (case-sensitive, untrimmed)
  // known header switches the section, and only lines under [mappings] are mapping rules.
  const headers = ['[racetool]', '[ignorelist]', '[replace]', '[sections]', '[mappings]', '[channels]', '[pretime]'];
  let section = '';
  for (let i = 0; i < lines.length; i++) {
    const raw = lines[i].replace(/\r$/, '');
    if (headers.includes(raw)) section = raw;
    if (section !== '[mappings]' || raw === '[mappings]') continue;
    const trimmed = raw.trim();
    if (!trimmed || trimmed.startsWith('#') || trimmed.startsWith('//')) continue;
    const semis: number[] = [];
    for (let j = 0; j < raw.length; j++) {
      if (raw[j] === ';') semis.push(j);
    }
    if (semis.length !== 2) continue;
    const orig = raw.slice(0, semis[0]).trim().toUpperCase();
    const newSection = raw.slice(semis[0] + 1, semis[1]).trim().toUpperCase();
    const maskPart = raw.slice(semis[1] + 1).trim();
    if (!newSection || !maskPart) continue;
    const regexLiterals = maskPart.match(/\/.*?\/i?/g);
    if (regexLiterals) {
      for (const lit of regexLiterals) {
        const caseInsensitive = lit.endsWith('/i');
        const body = lit.slice(1, caseInsensitive ? -2 : -1);
        let re: RegExp | null = null;
        try {
          re = new RegExp(body, caseInsensitive ? 'i' : '');
        } catch {
          re = null;
        }
        rules.push({ line: i + 1, orig, newSection, re });
      }
    } else {
      for (const token of maskPart.split(',')) {
        const mask = token.trim();
        if (!mask) continue;
        rules.push({ line: i + 1, orig, newSection, re: wildcardToRegExp(mask) });
      }
    }
  }
  return rules;
};

const simulateMapping = (rules: MappingRule[], release: string, startSection: string, recursiv: boolean): MappingSimResult => {
  const walk = (current: string, count: number, chain: MappingRule[]): MappingSimResult => {
    if (count > 500) return { finalSection: '', chain, loopError: true };
    for (const rule of rules) {
      const applicable = (rule.orig === '' && count === 1) || rule.orig === current;
      if (!applicable || !rule.re) continue;
      if (rule.re.test(release)) {
        if (recursiv && rule.newSection !== 'TRASH') {
          return walk(rule.newSection, count + 1, [...chain, rule]);
        }
        return { finalSection: rule.newSection, chain: [...chain, rule], loopError: false };
      }
    }
    return { finalSection: current, chain, loopError: false };
  };
  return walk(startSection, 1, []);
};

export function PrecatcherConfigEditor() {
  const [configContent, setConfigContent] = useState('');
  const [configMd5, setConfigMd5] = useState('');
  const [configPath, setConfigPath] = useState('');
  const [errors, setErrors] = useState<ConfigError[]>([]);
  const [syntaxOk, setSyntaxOk] = useState<boolean | null>(null);
  const [isCheckingSyntax, setIsCheckingSyntax] = useState(false);
  const [hasLoaded, setHasLoaded] = useState(false);
  const [testReleaseName, setTestReleaseName] = useState('');
  const [testSection, setTestSection] = useState('');
  const [recursivMapping, setRecursivMapping] = useState(false);

  const textareaRef = useRef<HTMLTextAreaElement | null>(null);
  const lineNumbersRef = useRef<HTMLPreElement | null>(null);
  const highlightRef = useRef<HTMLPreElement | null>(null);

  // Line numbers memoization
  const configLines = useMemo(() => configContent.split('\n'), [configContent]);
  const lineCount = Math.max(1, configLines.length);

  // Load config
  const loadMutation = useMutation({
    mutationFn: async () => {
      const res = await apiClient.post('/ApiPrecatcherService/GetPrecatcherConfig', {});
      const info = res.data.result?.[0] || res.data;
      return info;
    },
    onSuccess: (info) => {
      setConfigContent(info.Content || '');
      setConfigMd5(info.Md5 || '');
      setConfigPath(info.Path || '');
      setHasLoaded(true);
      setErrors([]);
      notifications.show({ title: 'Loaded', message: 'Precatcher config loaded.', color: 'green' });
    },
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' }),
  });

  // Validate config
  const validateMutation = useMutation({
    mutationFn: async (content: string) => {
      const res = await apiClient.post('/ApiPrecatcherService/ValidatePrecatcherConfig', { Content: content });
      return res.data.result?.[0] || res.data;
    },
  });

  // Save config
  const saveMutation = useMutation({
    mutationFn: async (reload: boolean) => {
      const res = await apiClient.post('/ApiPrecatcherService/SavePrecatcherConfig', {
        Content: configContent,
        ExpectedMd5: configMd5,
        Reload: reload,
      });
      return res.data.result?.[0] || res.data;
    },
    onSuccess: (data) => {
      if (!data.Ok) {
        let parsed: ConfigError[] = [];
        try {
          const raw = data.Errors;
          const arr = typeof raw === 'string' ? JSON.parse(raw) : raw;
          parsed = Array.isArray(arr) ? arr : [];
        } catch { parsed = []; }
        setErrors(parsed);
        notifications.show({ title: 'Save failed', message: data.Message || 'Could not save.', color: 'red' });
        return;
      }
      setErrors([]);
      setSyntaxOk(true);
      setConfigMd5(data.Md5 || '');
      notifications.show({ title: 'Saved', message: 'Precatcher config saved.', color: 'green' });
    },
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' }),
  });

  // Reload precatcher
  const reloadMutation = useMutation({
    mutationFn: async () => {
      await apiClient.post('/ApiPrecatcherService/ReloadPrecatcher', {});
    },
    onSuccess: () => notifications.show({ title: 'Reloaded', message: 'Precatcher reloaded.', color: 'green' }),
    onError: (err) => notifications.show({ title: 'Error', message: err.message, color: 'red' }),
  });

  // Syntax check runner
  const { mutate: validateConfig } = validateMutation;
  const runSyntaxCheck = useCallback((content: string, showToast: boolean) => {
    setIsCheckingSyntax(true);
    setSyntaxOk(null);
    validateConfig(content, {
      onSuccess: (data) => {
        let parsed: ConfigError[] = [];
        try {
          const raw = data.Errors;
          const arr = typeof raw === 'string' ? JSON.parse(raw) : raw;
          parsed = Array.isArray(arr) ? arr : [];
        } catch { parsed = []; }
        setErrors(parsed);
        setSyntaxOk(Boolean(data.Ok));
        setIsCheckingSyntax(false);
        if (showToast) {
          if (data.Ok) notifications.show({ title: 'Syntax OK', message: 'No errors.', color: 'green' });
          else notifications.show({ title: 'Syntax errors', message: `${parsed.length} error(s).`, color: 'red' });
        }
      },
      onError: () => setIsCheckingSyntax(false),
    });
  }, [validateConfig]);

  // Debounced syntax check
  useEffect(() => {
    if (!hasLoaded) return;
    const t = setTimeout(() => runSyntaxCheck(configContent, false), 600);
    return () => clearTimeout(t);
  }, [hasLoaded, configContent, runSyntaxCheck]);

  // Auto-load on mount
  const { mutate: loadConfig } = loadMutation;
  useEffect(() => {
    loadConfig();
  }, [loadConfig]);


  const focusLine = (lineNumber: number) => {
    const el = textareaRef.current;
    if (!el || lineNumber <= 0) return;
    const idx = Math.min(lineNumber - 1, configLines.length - 1);
    let offset = 0;
    for (let i = 0; i < idx; i++) offset += configLines[i].length + 1;
    requestAnimationFrame(() => {
      el.focus();
      const lineLength = configLines[idx]?.length ?? 0;
      el.setSelectionRange(offset, offset + lineLength);
    });
  };

  const syncScroll = () => {
    const el = textareaRef.current;
    const gutter = lineNumbersRef.current;
    const highlight = highlightRef.current;
    if (!el || !gutter || !highlight) return;
    gutter.scrollTop = el.scrollTop;
    highlight.style.transform = `translate(${-el.scrollLeft}px, ${-el.scrollTop}px)`;
  };

  const mappingRules = useMemo(() => parseMappingRules(configLines), [configLines]);

  const simResult = useMemo(() => {
    if (!testReleaseName.trim()) return null;
    return simulateMapping(mappingRules, testReleaseName, testSection.trim().toUpperCase(), recursivMapping);
  }, [mappingRules, testReleaseName, testSection, recursivMapping]);

  const chain = useMemo(() => simResult?.chain ?? [], [simResult]);

  const chainLines = useMemo(() => {
    const set = new Set<number>();
    chain.forEach((r) => set.add(r.line));
    return set;
  }, [chain]);

  const extraMatches = useMemo(() => {
    if (!simResult) return [];
    return mappingRules.filter((r) => r.re && r.re.test(testReleaseName) && !chain.includes(r));
  }, [mappingRules, simResult, chain, testReleaseName]);

  useEffect(() => {
    syncScroll();
  }, [configContent, chainLines]);

  const statusText = useMemo(() => {
    if (!testReleaseName.trim() || !simResult) return '';
    if (simResult.loopError) return 'Mapping loop stopped (>500 iterations).';
    if (simResult.chain.length > 0) return 'Mapping chain resolved.';
    return testSection.trim() ? 'No applicable rule — section unchanged.' : 'No applicable mapping rule matched.';
  }, [simResult, testReleaseName, testSection]);

  const lineHeightPx = 20;

  if (loadMutation.isPending) return <Center h={400}><Loader size="xl" /></Center>;

  return (
    <Stack gap="md">
      <Group justify="space-between">
        <Title order={3}>Precatcher Configuration</Title>
        <Group>
          <Button variant="default" loading={loadMutation.isPending} onClick={() => loadMutation.mutate()}>
            Reload from disk
          </Button>
          <Button variant="default" loading={isCheckingSyntax} onClick={() => runSyntaxCheck(configContent, true)} disabled={!hasLoaded}>
            Syntax check
          </Button>
          <Button variant="outline" loading={reloadMutation.isPending} onClick={() => reloadMutation.mutate()}>
            Reload precatcher
          </Button>
          <Button loading={saveMutation.isPending} onClick={() => saveMutation.mutate(true)} disabled={!hasLoaded || syntaxOk === false || isCheckingSyntax}>
            Save
          </Button>
        </Group>
      </Group>

      {hasLoaded && (
        <Group>
          {isCheckingSyntax && <Badge variant="light">Checking syntax…</Badge>}
          {syntaxOk === true && <Badge color="green" variant="light">Syntax OK</Badge>}
          {syntaxOk === false && <Badge color="red" variant="light">Syntax errors</Badge>}
        </Group>
      )}

      {hasLoaded && (
        <Text size="xs" c="dimmed" lineClamp={1} title={configPath}>
          File: {configPath}
        </Text>
      )}

      {errors.length > 0 && (
        <Alert color="red" title="Validation errors">
          <ScrollArea h={160}>
            {errors.slice(0, 250).map((e) => (
              <Text
                key={`${e.line}-${e.message}`}
                size="sm"
                style={{ cursor: 'pointer' }}
                onClick={() => focusLine(e.line)}
              >
                Line {e.line}: {e.message}
              </Text>
            ))}
          </ScrollArea>
        </Alert>
      )}

      <Card withBorder padding="sm" radius="md">
        <Stack gap="xs">
          <TextInput
            label="Test release name"
            placeholder="Paste a release name..."
            value={testReleaseName}
            onChange={(e) => setTestReleaseName(e.currentTarget.value)}
          />
          <TextInput
            label="Detected section"
            placeholder="Optional section from the announce"
            value={testSection}
            onChange={(e) => setTestSection(e.currentTarget.value)}
          />
          <Checkbox
            label="recursiv_mapping (follow mapping chains)"
            checked={recursivMapping}
            onChange={(e) => setRecursivMapping(e.currentTarget.checked)}
          />
          {statusText && <Text size="xs" c="dimmed">{statusText}</Text>}
          {simResult && (
            <Card withBorder padding="xs" radius="sm">
              <Group gap="xs">
                <Text fw={600} size="sm">Final section:</Text>
                <Badge
                  color={simResult.loopError ? 'red' : simResult.chain.length > 0 ? 'blue' : 'gray'}
                  variant="light"
                >
                  {simResult.loopError ? 'loop (>500)' : simResult.finalSection || '(empty)'}
                </Badge>
              </Group>
              {chain.length > 0 && (
                <Stack gap={4} mt={6}>
                  {chain.map((rule, index) => (
                    <UnstyledButton key={index} onClick={() => focusLine(rule.line)}>
                      <Text size="xs">Line {rule.line} · {rule.orig || 'Global'} → {rule.newSection}</Text>
                    </UnstyledButton>
                  ))}
                </Stack>
              )}
              {extraMatches.length > 0 && (
                <Stack gap={4} mt={6}>
                  <Text size="xs" c="dimmed">Other rules that match the release name</Text>
                  {extraMatches.map((rule, index) => (
                    <UnstyledButton key={index} onClick={() => focusLine(rule.line)}>
                      <Text size="xs" c="dimmed">Line {rule.line} · {rule.orig || 'Global'} → {rule.newSection}</Text>
                    </UnstyledButton>
                  ))}
                </Stack>
              )}
            </Card>
          )}
        </Stack>
      </Card>

      <div
        style={{
          border: '1px solid var(--mantine-color-default-border)',
          borderRadius: 'var(--mantine-radius-md)',
          overflow: 'hidden',
          display: 'flex',
          background: 'var(--mantine-color-default)',
        }}
      >
        <pre
          ref={lineNumbersRef}
          style={{
            margin: 0,
            padding: '12px 10px 12px 12px',
            width: 52,
            textAlign: 'right',
            color: 'var(--mantine-color-dimmed)',
            background: 'var(--mantine-color-default-hover)',
            borderRight: '1px solid var(--mantine-color-default-border)',
            fontFamily: 'ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, "Liberation Mono", "Courier New", monospace',
            fontSize: 13,
            lineHeight: `${lineHeightPx}px`,
            overflow: 'hidden',
            userSelect: 'none',
          }}
        >
          {Array.from({ length: lineCount }, (_, idx) => {
            const lineNumber = idx + 1;
            const isMatched = chainLines.has(lineNumber);
            return (
              <div
                key={lineNumber}
                style={{
                  background: isMatched ? 'var(--mantine-color-yellow-light)' : 'transparent',
                  color: isMatched ? 'var(--mantine-color-yellow-8)' : 'inherit',
                  lineHeight: `${lineHeightPx}px`,
                }}
              >
                {lineNumber}
              </div>
            );
          })}
        </pre>
        <div style={{ position: 'relative', flex: 1 }}>
          <pre
            ref={highlightRef}
            style={{
              position: 'absolute',
              top: 0,
              left: 0,
              right: 0,
              bottom: 0,
              margin: 0,
              padding: '12px 12px 12px 10px',
              fontFamily: 'ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, "Liberation Mono", "Courier New", monospace',
              fontSize: 13,
              lineHeight: `${lineHeightPx}px`,
              whiteSpace: 'pre',
              pointerEvents: 'none',
              color: 'transparent',
              zIndex: 2,
            }}
          >
            {Array.from({ length: lineCount }, (_, idx) => {
              const lineNumber = idx + 1;
              const isMatched = chainLines.has(lineNumber);
              return (
                <div
                  key={`hl-${lineNumber}`}
                  style={{
                    background: isMatched ? 'var(--mantine-color-yellow-light)' : 'transparent',
                    lineHeight: `${lineHeightPx}px`,
                  }}
                >
                  {configLines[idx] ?? ''}
                </div>
              );
            })}
          </pre>
          <Textarea
            value={configContent}
            onChange={(e) => setConfigContent(e.currentTarget.value)}
            onScroll={syncScroll}
            autosize
            minRows={30}
            wrap="off"
            variant="unstyled"
            ref={textareaRef}
            styles={{
              root: { position: 'relative', zIndex: 1 },
              input: {
                padding: '12px 12px 12px 10px',
                fontFamily: 'ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, "Liberation Mono", "Courier New", monospace',
                fontSize: 13,
                lineHeight: `${lineHeightPx}px`,
                whiteSpace: 'pre',
                overflowX: 'auto',
                background: 'transparent',
              },
            }}
          />
        </div>
      </div>
    </Stack>
  );
}
