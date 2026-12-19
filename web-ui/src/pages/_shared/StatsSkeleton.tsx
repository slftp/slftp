import { Stack } from '@mantine/core';
import './statsShared.css';

// Placeholder for the first load: four tiles and a table block.
export function StatsSkeleton() {
  return (
    <Stack gap="md" aria-busy="true" aria-label="Loading statistics">
      <div className="sd-skel-tiles">
        {[0, 1, 2, 3].map((i) => <div key={i} className="sd-skel" style={{ height: 92 }} />)}
      </div>
      <div className="sd-skel" style={{ height: 320 }} />
    </Stack>
  );
}
