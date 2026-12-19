import './statsShared.css';

// Magnitude bar scaled against the largest value in the current list.
export function Bar({ value, max, color, width = 56 }: { value: number; max: number; color: string; width?: number }) {
  const pct = max > 0 ? Math.max(3, Math.min(100, (value / max) * 100)) : 0;
  return (
    <div className="sd-bar" style={{ width }} aria-hidden="true">
      <i style={{ width: `${pct}%`, background: color }} />
    </div>
  );
}

// Split of one site's traffic into two directions: two segments sharing the full width.
export function BalanceBar({ inBytes, outBytes, inColor, outColor, width }: { inBytes: number; outBytes: number; inColor: string; outColor: string; width?: number }) {
  const total = inBytes + outBytes;
  return (
    <div className="sd-balance" style={width ? { width } : undefined} aria-hidden="true">
      {total > 0 && (
        <>
          <i style={{ flex: inBytes, background: inColor }} />
          <i style={{ flex: outBytes, background: outColor }} />
        </>
      )}
    </div>
  );
}
