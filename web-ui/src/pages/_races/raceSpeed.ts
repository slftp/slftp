import type { SpeedBucket } from './raceTypes';

// Speed handling, the same method as the backend's release aggregation: files
// under 1 MB finish within one block and report a meaningless instantaneous
// speed, so they give no sample; the remaining samples are trimmed to p5..p95
// (from 10 samples on) and averaged weighted by volume (bytes / time), so a few
// mismeasured transfers cannot skew the result.
export const SPEED_MIN_BYTES = 1024 * 1024;
const TRIM_MIN_SAMPLES = 10;

export type SpeedSample = { size: number; speed: number };

/** Whether a transfer of this size reports a usable speed. */
export const isReliableSpeed = (sizeBytes?: number) => (sizeBytes || 0) >= SPEED_MIN_BYTES;

export function speedSample(speedKBs?: number, sizeBytes?: number): SpeedSample | null {
  const speed = speedKBs || 0;
  const size = sizeBytes || 0;
  return speed > 0 && size >= SPEED_MIN_BYTES ? { size, speed } : null;
}

function percentile(sortedAsc: number[], frac: number): number {
  const idx = Math.min(sortedAsc.length - 1, Math.max(0, Math.round(frac * (sortedAsc.length - 1))));
  return sortedAsc[idx];
}

/** Volume-weighted average in KiB/s; `samples` is how many transfers counted. */
export function aggSpeed(samples: SpeedSample[]): { avg: number; samples: number } {
  const n = samples.length;
  if (!n) return { avg: 0, samples: 0 };
  const speeds = samples.map((s) => s.speed).sort((a, b) => a - b);
  const lo = n >= TRIM_MIN_SAMPLES ? percentile(speeds, 0.05) : speeds[0];
  const hi = n >= TRIM_MIN_SAMPLES ? percentile(speeds, 0.95) : speeds[n - 1];
  let bytes = 0;
  let secs = 0;
  let kept = 0;
  for (const s of samples) {
    if (s.speed < lo || s.speed > hi) continue;
    bytes += s.size;
    secs += s.size / (s.speed * 1024);
    kept += 1;
  }
  return { avg: secs > 0 ? bytes / secs / 1024 : 0, samples: kept };
}

/** Median of the positive values: the reference for bars and speed colours. */
export function median(values: number[]): number {
  const v = values.filter((x) => x > 0).sort((a, b) => a - b);
  if (!v.length) return 0;
  const mid = Math.floor(v.length / 2);
  return v.length % 2 ? v[mid] : (v[mid - 1] + v[mid]) / 2;
}

// Speed class relative to the typical (median) speed of the view: fast from
// 66 %, medium from 33 %, slow below. The filter uses the same classes, so it
// shows exactly the rows tinted in that colour.
export function speedTone(kbs: number, reference: number): Exclude<SpeedBucket, 'all'> | null {
  if (reference <= 0 || kbs <= 0) return null;
  const ratio = kbs / reference;
  if (ratio >= 0.66) return 'fast';
  if (ratio >= 0.33) return 'medium';
  return 'slow';
}

export function matchesSpeed(kbs: number, bucket: SpeedBucket, reference: number): boolean {
  return bucket === 'all' || speedTone(kbs, reference) === bucket;
}
