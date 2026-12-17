import { useEffect } from 'react';

// Sets body[data-idle] after IDLE_MS without pointer, key, wheel or touch input
// and clears it on the next input. CSS turns that into --loop-state: paused, so
// endless ambient loops (Vision's drifting background, live-dot pulses) rest
// while nobody uses the page: under software rendering an open Vision page
// otherwise keeps about one CPU core busy. Live data keeps updating, and one-off
// effects still play. Loops opt in with
// `animation-play-state: var(--loop-state, running)` after their `animation`.
const IDLE_MS = 30_000;
const CHECK_MS = 5_000;
const INPUT_EVENTS = ['pointermove', 'pointerdown', 'keydown', 'wheel', 'touchstart'] as const;

export function useIdleFlag(idleMs = IDLE_MS): void {
  useEffect(() => {
    const body = document.body;
    let lastInput = performance.now();
    // Input only stamps the time; a slow interval decides about idling, so a
    // moving pointer costs no timer churn.
    const onInput = () => {
      lastInput = performance.now();
      if (body.hasAttribute('data-idle')) body.removeAttribute('data-idle');
    };
    const check = window.setInterval(() => {
      if (performance.now() - lastInput >= idleMs) body.setAttribute('data-idle', '');
    }, CHECK_MS);
    INPUT_EVENTS.forEach((type) => window.addEventListener(type, onInput, { passive: true, capture: true }));
    return () => {
      window.clearInterval(check);
      INPUT_EVENTS.forEach((type) => window.removeEventListener(type, onInput, { capture: true }));
      body.removeAttribute('data-idle');
    };
  }, [idleMs]);
}
