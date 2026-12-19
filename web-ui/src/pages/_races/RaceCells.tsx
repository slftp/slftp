import { Tooltip } from '@mantine/core';
import { IconArrowNarrowRight } from '@tabler/icons-react';
import type { CSSProperties } from 'react';
import { formatBytes, formatSpeed } from '../_shared/format';
import { GLASS_TOOLTIP_STYLES, INFO_TOOLTIP_EVENTS } from '../../components/tooltip';
import { sectionHue } from './raceFormat';
import { useSiteColor } from './raceContext';
import { isReliableSpeed, speedTone } from './raceSpeed';
import { splitSections } from './raceTypes';
import './Races.css';

// Building blocks of the Races DB tables and cards. Colours come from the
// theme-aware variables in Races.css.

export function SectionBadge({ section }: { section?: string }) {
  const values = splitSections(section);
  if (!values.length) return <span className="ra-section" data-empty="true">No section</span>;
  const badges = values.map((value) => <span key={value} className="ra-section" style={{ '--ra-hue': sectionHue(value) } as CSSProperties}>{value}</span>);
  return badges.length > 1 ? <span className="ra-sections">{badges}</span> : badges[0];
}

// Site name in its view colour; fixed width and monospace so routes line up in columns.
export function SiteChip({ name }: { name?: string }) {
  const v = (name || '').trim() || 'unknown';
  return <span className="ra-site" style={{ '--ra-c': useSiteColor(v) } as CSSProperties}>{v}</span>;
}

export function SiteFlow({ src, dst }: { src?: string; dst?: string }) {
  const s = (src || '').trim();
  const d = (dst || '').trim();
  return (
    <span className="ra-flow">
      <SiteChip name={s} />
      <IconArrowNarrowRight size={14} className="ra-flow-arrow" aria-label="to" />
      <SiteChip name={d} />
    </span>
  );
}

const pct = (value: number, max: number) => (max > 0 ? Math.max(3, Math.min(100, (value / max) * 100)) : 0);

function Bar({ value, max, tone }: { value: number; max: number; tone: string }) {
  return <span className="ra-bar" aria-hidden="true"><i data-tone={tone} style={{ width: `${pct(value, max)}%` }} /></span>;
}

export function SizeCell({ bytes, max, bar = true }: { bytes?: number; max: number; bar?: boolean }) {
  return (
    <span className="ra-metric">
      <span className="ra-num" data-tone="size">{formatBytes(bytes || 0)}</span>
      {bar && <Bar value={bytes || 0} max={max} tone="size" />}
    </span>
  );
}

export function CountCell({ count, max, bar = true }: { count: number; max: number; bar?: boolean }) {
  return (
    <span className="ra-metric">
      <span className="ra-num">{count.toLocaleString()}</span>
      {bar && <Bar value={count} max={max} tone="count" />}
    </span>
  );
}

// Speed against the typical speed of the view: green, amber or red with a bar.
// `sizeBytes` marks a single transfer; under 1 MB its speed is not meaningful
// and is shown dimmed without colour.
export function SpeedCell({ kbs, reference, sizeBytes, bar = true }: { kbs?: number; reference: number; sizeBytes?: number; bar?: boolean }) {
  const v = kbs || 0;
  if (v <= 0) return <span className="ra-num ra-dim">—</span>;
  if (sizeBytes !== undefined && !isReliableSpeed(sizeBytes)) {
    return (
      <Tooltip label="Small file: finished within one block, so its speed is not meaningful and not counted." multiline w={240} withArrow styles={GLASS_TOOLTIP_STYLES} events={INFO_TOOLTIP_EVENTS}>
        <span className="ra-num ra-dim" tabIndex={0}>{formatSpeed(v)}</span>
      </Tooltip>
    );
  }
  const tone = speedTone(v, reference) ?? 'fast';
  return (
    <span className="ra-metric">
      <span className="ra-num" data-tone={tone}>{formatSpeed(v)}</span>
      {bar && <Bar value={v} max={reference} tone={tone} />}
    </span>
  );
}
