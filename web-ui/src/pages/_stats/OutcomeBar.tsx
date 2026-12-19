import { PALETTE } from '../../components/palette';
import '../_shared/statsShared.css';
import type { SlowKickRoute } from './statsTypes';

// Finished attempts split into successful, slow kicks and other failures. Every
// outcome that happened stays visible, however small its share; round ends would
// cut a narrow last part down to a dot that looks thinner than the rest.
export function OutcomeBar({ row, width }: {
  row: Pick<SlowKickRoute, 'successful' | 'count' | 'legacyCount' | 'otherFailures'>;
  width?: number;
}) {
  const parts = [
    { value: row.successful, color: PALETTE.ok },
    { value: row.count - row.legacyCount, color: PALETTE.bad },
    { value: row.otherFailures, color: PALETTE.warn },
  ].filter((part) => part.value > 0);
  return (
    <div className="sd-balance" style={{ width, borderRadius: 1 }} aria-hidden="true">
      {parts.map((part) => <i key={part.color} style={{ flex: part.value, minWidth: 4, background: part.color }} />)}
    </div>
  );
}
