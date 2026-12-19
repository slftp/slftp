import type { ReactNode } from 'react';
import { Group, Table, Text, UnstyledButton } from '@mantine/core';
import { IconChevronDown, IconChevronUp, IconSelector } from '@tabler/icons-react';
import { getAriaSort, getSortButtonLabel } from './sortA11y';
import type { SortDir, SortState } from './sortA11y';

type OnSort = (key: string, firstDir?: SortDir) => void;

function SortButton({ label, ariaName, columnKey, sort, onSort, align, firstDir, small, inline }: {
  label: string; ariaName?: string; columnKey: string; sort: SortState; onSort: OnSort;
  align: 'left' | 'right'; firstDir: SortDir; small?: boolean; inline?: boolean;
}) {
  const active = sort.key === columnKey;
  return (
    <UnstyledButton
      type="button"
      onClick={() => onSort(columnKey, firstDir)}
      aria-label={getSortButtonLabel(ariaName ?? label, active, sort.dir)}
      style={{ display: inline ? 'inline-block' : 'block', width: inline ? undefined : '100%', color: 'inherit', cursor: 'pointer', userSelect: 'none' }}
    >
      <Group gap={4} wrap="nowrap" justify={align === 'right' ? 'flex-end' : 'flex-start'}>
        <Text component="span" size={small ? '10px' : '11px'} fw="var(--fw-bold)" tt="uppercase" c={active ? 'var(--primary-light)' : 'dimmed'} style={{ letterSpacing: '0.06em', opacity: small && !active ? 0.8 : 1 }}>{label}</Text>
        {active
          ? (sort.dir === 'asc' ? <IconChevronUp size={small ? 11 : 13} /> : <IconChevronDown size={small ? 11 : 13} />)
          : <IconSelector size={small ? 11 : 13} style={{ opacity: 0.35 }} />}
      </Group>
    </UnstyledButton>
  );
}

// Sort-aware header cell, usable by keyboard and screen readers. `sub` adds a
// second, smaller sort button below (a column that holds two figures); `info`
// sits next to the label (e.g. an explanation tooltip) and does not sort.
export function SortableTh({ label, columnKey, sort, onSort, align = 'left', firstDir = 'desc', sub, sortLabel, className, info }: {
  label: string;
  columnKey: string;
  sort: SortState;
  onSort: OnSort;
  align?: 'left' | 'right';
  firstDir?: SortDir;
  sub?: { label: string; columnKey: string };
  /** Name used for screen readers when the visible label is ambiguous (e.g. "Up" in two groups). */
  sortLabel?: string;
  className?: string;
  info?: ReactNode;
}) {
  const active = sort.key === columnKey || sort.key === sub?.columnKey;
  const main = <SortButton label={label} ariaName={sortLabel ?? label} columnKey={columnKey} sort={sort} onSort={onSort} align={align} firstDir={firstDir} inline={!!info} />;
  return (
    <Table.Th scope="col" className={className} aria-sort={getAriaSort(active, sort.dir)} style={{ whiteSpace: 'nowrap', textAlign: align }}>
      {info
        ? <Group gap={4} wrap="nowrap" justify={align === 'right' ? 'flex-end' : 'flex-start'}>{main}{info}</Group>
        : main}
      {sub && <SortButton label={sub.label} columnKey={sub.columnKey} sort={sort} onSort={onSort} align={align} firstDir="desc" small />}
    </Table.Th>
  );
}
