import { useCountUpProgress, type CountUpIntro } from './countUp';

export function CountUp({ id, value, intro, delayMs = 0, decimals = 0, format = String }: {
  id: string;
  value: number;
  intro: CountUpIntro;
  delayMs?: number;
  decimals?: number;
  format?: (value: number) => string;
}) {
  const progress = useCountUpProgress(id, intro, delayMs);
  const factor = 10 ** decimals;
  const shown = progress === null ? value : Math.round(value * progress * factor) / factor;
  return <>{format(shown)}</>;
}
