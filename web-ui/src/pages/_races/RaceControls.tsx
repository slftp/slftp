import { ActionIcon, Badge, Button, MultiSelect, Paper, Popover, SegmentedControl, Select, Stack, Text, TextInput } from '@mantine/core';
import { IconAdjustmentsHorizontal, IconArrowBarRight, IconArrowBarToRight, IconFilterOff, IconSearch, IconX } from '@tabler/icons-react';
import {
  MIN_SIZE_OPTIONS, MIN_TRANSFERS_OPTIONS, NO_LIST_FILTERS, NO_TRANSFER_FILTERS, PERIODS,
  type ListFilters, type RacePeriod, type SpeedBucket, type TransferFilters,
} from './raceTypes';
import '../_shared/statsShared.css';
import './Races.css';

const SPEED_OPTIONS: { value: SpeedBucket; label: string }[] = [
  { value: 'all', label: 'All' }, { value: 'fast', label: 'Fast' }, { value: 'medium', label: 'Medium' }, { value: 'slow', label: 'Slow' },
];

// Speed class filter; the dots match the colours in the tables.
function SpeedFilter({ value, onChange, label }: { value: SpeedBucket; onChange: (v: SpeedBucket) => void; label: string }) {
  return (
    <div>
      <Text size="sm" fw={500} mb={4}>{label}</Text>
      <SegmentedControl
        fullWidth
        value={value}
        onChange={(v) => onChange(v as SpeedBucket)}
        data={SPEED_OPTIONS.map((o) => ({
          value: o.value,
          label: <span className="ra-speed-opt">{o.value !== 'all' && <i data-tone={o.value} />}{o.label}</span>,
        }))}
      />
    </div>
  );
}

function SearchField({ label, placeholder, value, onChange }: { label: string; placeholder: string; value: string; onChange: (v: string) => void }) {
  return (
    <TextInput
      label={label}
      placeholder={placeholder}
      value={value}
      onChange={(e) => onChange(e.currentTarget.value)}
      leftSection={<IconSearch size={15} />}
      rightSection={value ? (
        <ActionIcon variant="subtle" color="gray" size="sm" aria-label="Clear search" onClick={() => onChange('')}><IconX size={14} /></ActionIcon>
      ) : null}
    />
  );
}

// Release list: search over the whole database, period, sections and, folded
// away, the filters that act on the loaded releases only.
export function ReleaseControls({
  search, onSearch, period, onPeriod, filters, onFilters, sectionOptions,
}: {
  search: string; onSearch: (v: string) => void;
  period: RacePeriod; onPeriod: (v: RacePeriod) => void;
  filters: ListFilters; onFilters: (next: Partial<ListFilters>) => void;
  sectionOptions: string[];
}) {
  const more = (filters.minSizeBytes > 0 ? 1 : 0) + (filters.minTransfers > 0 ? 1 : 0) + (filters.speed !== 'all' ? 1 : 0);
  return (
    <Paper className="vision-card" p="md" radius="md">
      <div className="sd-controls">
        <div className="ra-ctl-search"><SearchField label="Find a release" placeholder="Any part of the name" value={search} onChange={onSearch} /></div>
        <div className="ra-ctl-period">
          <Text size="sm" fw={500} mb={4}>Period</Text>
          <SegmentedControl fullWidth value={period} onChange={(v) => onPeriod(v as RacePeriod)} data={PERIODS.map((p) => ({ value: p.value, label: p.label }))} />
        </div>
        <MultiSelect
          className="ra-ctl-section"
          label="Section"
          placeholder={filters.sections.length ? '' : 'Any section'}
          data={sectionOptions}
          value={filters.sections}
          onChange={(v) => onFilters({ sections: v })}
          searchable clearable hidePickedOptions
          nothingFoundMessage="No such section"
          comboboxProps={{ withinPortal: true, shadow: 'md' }}
        />
        <Popover position="bottom-end" shadow="md" width={300} withinPortal>
          <Popover.Target>
            <Button
              variant="default"
              leftSection={<IconAdjustmentsHorizontal size={16} />}
              rightSection={more > 0 ? <Badge size="xs" circle>{more}</Badge> : null}
              className="ra-ctl-more"
            >
              More filters
            </Button>
          </Popover.Target>
          <Popover.Dropdown>
            <Stack gap="sm">
              <Text size="xs" c="dimmed">These act on the releases loaded so far.</Text>
              <Select label="Min volume" data={MIN_SIZE_OPTIONS} value={String(filters.minSizeBytes)} allowDeselect={false} onChange={(v) => onFilters({ minSizeBytes: Number(v) || 0 })} comboboxProps={{ withinPortal: false }} />
              <Select label="Min transfers" data={MIN_TRANSFERS_OPTIONS} value={String(filters.minTransfers)} allowDeselect={false} onChange={(v) => onFilters({ minTransfers: Number(v) || 0 })} comboboxProps={{ withinPortal: false }} />
              <SpeedFilter label="Average speed" value={filters.speed} onChange={(v) => onFilters({ speed: v })} />
              {more > 0 && (
                <Button variant="subtle" color="gray" size="xs" leftSection={<IconFilterOff size={14} />} onClick={() => onFilters({ ...NO_LIST_FILTERS, sections: filters.sections })}>
                  Clear these filters
                </Button>
              )}
            </Stack>
          </Popover.Dropdown>
        </Popover>
      </div>
    </Paper>
  );
}

// Transfers of one release: search, source, destination and speed class.
export function TransferControls({
  query, onQuery, filters, onFilters, srcOptions, dstOptions,
}: {
  query: string; onQuery: (v: string) => void;
  filters: TransferFilters; onFilters: (next: Partial<TransferFilters>) => void;
  srcOptions: string[]; dstOptions: string[];
}) {
  const active = (filters.src.length ? 1 : 0) + (filters.dst.length ? 1 : 0) + (filters.speed !== 'all' ? 1 : 0) + (query ? 1 : 0);
  const select = { searchable: true, clearable: true, hidePickedOptions: true, comboboxProps: { withinPortal: true, shadow: 'md' as const } };
  return (
    <Paper className="vision-card" p="md" radius="md">
      <div className="sd-controls">
        <div className="ra-ctl-search"><SearchField label="Find a file or site" placeholder="File name or site" value={query} onChange={onQuery} /></div>
        <MultiSelect {...select} className="ra-ctl-section" label="Source" placeholder={filters.src.length ? '' : 'Any source'} leftSection={<IconArrowBarRight size={15} />} data={srcOptions} value={filters.src} onChange={(v) => onFilters({ src: v })} />
        <MultiSelect {...select} className="ra-ctl-section" label="Destination" placeholder={filters.dst.length ? '' : 'Any destination'} leftSection={<IconArrowBarToRight size={15} />} data={dstOptions} value={filters.dst} onChange={(v) => onFilters({ dst: v })} />
        <div className="ra-ctl-speed"><SpeedFilter label="Speed" value={filters.speed} onChange={(v) => onFilters({ speed: v })} /></div>
        {active > 0 && (
          <Button variant="subtle" color="gray" leftSection={<IconFilterOff size={14} />} onClick={() => { onFilters(NO_TRANSFER_FILTERS); onQuery(''); }}>
            Clear ({active})
          </Button>
        )}
      </div>
    </Paper>
  );
}
