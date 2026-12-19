import { tint } from '../../components/palette';
import { useIsFlat } from '../../context/ThemeContext';

// Site label: a glowing colour dot + the name in normal text colour. The name
// shortens with an ellipsis when the space is tight.
export function SiteChip({ name, color }: { name: string; color: string }) {
  const v = name.trim() || 'unknown';
  const isFlat = useIsFlat();
  return (
    <span className="sd-chip" title={v}>
      <span className="sd-chip-dot" style={{ background: color, boxShadow: isFlat ? 'none' : `0 0 6px ${tint(color, 67)}` }} />
      <span className="sd-chip-name">{v}</span>
    </span>
  );
}
