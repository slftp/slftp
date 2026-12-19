/** Release names break after dots, dashes and underscores instead of mid-word. */
export function BreakableName({ name }: { name: string }) {
  const parts = name.split(/(?<=[._-])/);
  return <>{parts.map((part, i) => <span key={i}>{part}{i < parts.length - 1 && <wbr />}</span>)}</>;
}
