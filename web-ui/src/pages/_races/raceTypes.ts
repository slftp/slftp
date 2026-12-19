// Shapes and option lists of the Races DB page.

/** One release as aggregated by the backend (GetRaceReleases) over the whole stats DB. */
export type ReleaseSummary = {
  Release: string;
  Section: string;
  EarliestTsUnix: number;
  LatestTsUnix: number;
  TransferCount: number;
  /** Recorded full release size, else the summed size of the logged files. */
  TotalSizeBytes: number;
  /** Volume-weighted average speed in KiB/s, 0 = no usable speed samples. */
  AvgSpeedKBs: number;
};

export type ReleasesPage = { items: ReleaseSummary[]; hasMore: boolean; error: string };

export type RacePeriod = '3h' | '24h' | '7d' | 'all';

export const PERIODS: { value: RacePeriod; label: string; secs: number }[] = [
  { value: '3h', label: '3 h', secs: 3 * 3600 },
  { value: '24h', label: '24 h', secs: 24 * 3600 },
  { value: '7d', label: '7 days', secs: 7 * 86400 },
  { value: 'all', label: 'All', secs: 0 },
];

export type SpeedBucket = 'all' | 'fast' | 'medium' | 'slow';

/** Release list: sections and search go to the server, the rest acts on the loaded releases. */
export type ListFilters = { sections: string[]; minSizeBytes: number; minTransfers: number; speed: SpeedBucket };
export const NO_LIST_FILTERS: ListFilters = { sections: [], minSizeBytes: 0, minTransfers: 0, speed: 'all' };

/** Transfers of one release. */
export type TransferFilters = { src: string[]; dst: string[]; speed: SpeedBucket };
export const NO_TRANSFER_FILTERS: TransferFilters = { src: [], dst: [], speed: 'all' };

export const MIN_SIZE_OPTIONS = [
  { value: '0', label: 'Any size' },
  { value: String(100 * 1024 ** 2), label: '≥ 100 MB' },
  { value: String(500 * 1024 ** 2), label: '≥ 500 MB' },
  { value: String(1024 ** 3), label: '≥ 1 GB' },
  { value: String(5 * 1024 ** 3), label: '≥ 5 GB' },
  { value: String(10 * 1024 ** 3), label: '≥ 10 GB' },
  { value: String(50 * 1024 ** 3), label: '≥ 50 GB' },
];

export const MIN_TRANSFERS_OPTIONS = [
  { value: '0', label: 'Any count' },
  { value: '5', label: '≥ 5' },
  { value: '10', label: '≥ 10' },
  { value: '25', label: '≥ 25' },
  { value: '50', label: '≥ 50' },
  { value: '100', label: '≥ 100' },
];

/** slFtp lists every section a release was raced in, comma separated. */
export const splitSections = (value?: string) => (value || '').split(',').map((v) => v.trim()).filter(Boolean);
