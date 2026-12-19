import { useEffect, useState } from 'react';
import { useIsFlat } from '../../context/ThemeContext';

// Vision intro: a main figure counts up from 0 the first time it appears during
// a dashboard visit, starting with its card's entrance. Start times live in the
// Dashboard: a remount mid-count (say, after a loading state) resumes where it
// was, and later polls show values directly, never replaying the count. The flat
// themes and reduced motion skip it.
const COUNT_UP_MS = 900;
export type CountUpIntro = { startedAt: number; begins: Map<string, number> };

// Eased progress (0..1) at `now`, or null once the count is complete.
function countUpProgress(begin: number | undefined, now: number): number | null {
  if (begin === undefined) return 0;
  const t = Math.max(0, now - begin) / COUNT_UP_MS;
  return t >= 1 ? null : 1 - (1 - t) ** 3;
}

// Shared clock for one intro id: every consumer of the same id (the Active
// Sites figure and its strip) reads the same start time and stays in step.
export function useCountUpProgress(id: string, intro: CountUpIntro, delayMs: number): number | null {
  const isFlat = useIsFlat();
  // Read the media query directly: the Mantine hook reports false on the first
  // render, which would start the count before reduced motion is known.
  const [initialProgress] = useState(() => (
    isFlat || window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
      ? null
      : countUpProgress(intro.begins.get(id), performance.now())
  ));
  const [progress, setProgress] = useState(initialProgress);
  const animate = initialProgress !== null;

  useEffect(() => {
    if (!animate) return;
    let begin = intro.begins.get(id);
    if (begin === undefined) {
      begin = Math.max(performance.now(), intro.startedAt + delayMs);
      intro.begins.set(id, begin);
    }
    let frame = 0;
    const tick = (now: number) => {
      const next = countUpProgress(begin, now);
      setProgress(next);
      if (next !== null) frame = requestAnimationFrame(tick);
    };
    frame = requestAnimationFrame(tick);
    return () => cancelAnimationFrame(frame);
  }, [animate, id, intro, delayMs]);

  return progress;
}
