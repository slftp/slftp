import type { ReactNode } from 'react';
import NumberFlow, { type Format } from '@number-flow/react';
import { useFancyMotion } from './useFancyMotion';

// A live figure whose digits roll to the new value when it changes (Vision,
// NumberFlow). The flat themes and reduced motion show the same text
// without movement. A missing value shows `missing`, never a zero.
export function LiveNumber({ value, format, prefix, suffix, missing = 'N/A' }: {
  value?: number;
  format?: Format;
  prefix?: string;
  suffix?: string;
  missing?: ReactNode;
}) {
  const fancy = useFancyMotion();
  if (value === undefined || !Number.isFinite(value)) return <>{missing}</>;
  if (!fancy) return <>{prefix}{value.toLocaleString(undefined, format)}{suffix}</>;
  return <NumberFlow value={value} format={format} prefix={prefix} suffix={suffix} willChange={false} />;
}
