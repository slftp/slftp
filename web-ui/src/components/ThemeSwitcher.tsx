import { Menu, ActionIcon, Tooltip, Box } from '@mantine/core';
import { IconCheck, IconPalette } from '@tabler/icons-react';
import type { MouseEvent } from 'react';
import { useTheme, type ThemeChangeOrigin } from '../context/ThemeContext';

const check = <IconCheck size={14} stroke={1.5} style={{ color: 'var(--accent)' }} />;

// Page colour with the accent as a dot, so each theme shows what it looks like.
function Swatch({ colors: [page, accent] }: { colors: [string, string] }) {
  return (
    <Box
      aria-hidden
      style={{
        width: 14,
        height: 14,
        borderRadius: '50%',
        background: `radial-gradient(circle at 50% 50%, ${accent} 0 3px, ${page} 3.5px)`,
        boxShadow: 'inset 0 0 0 1px var(--border-strong)',
      }}
    />
  );
}

// Where the theme change starts: the pointer, or the middle of the item when
// it was chosen with the keyboard (no pointer position).
function changeOrigin(event: MouseEvent<HTMLElement>): ThemeChangeOrigin {
  if (event.clientX || event.clientY) return { x: event.clientX, y: event.clientY };
  const rect = event.currentTarget.getBoundingClientRect();
  return { x: rect.left + rect.width / 2, y: rect.top + rect.height / 2 };
}

export function ThemeSwitcher() {
  const {
    currentTheme, setTheme, themeLabel, availableThemes,
    currentDensity, setDensity, densityLabel, availableDensities,
  } = useTheme();

  return (
    <Menu position="bottom-end" offset={4} width={200}>
      <Menu.Target>
        <Tooltip label={`${themeLabel} · ${densityLabel}`} position="bottom">
          <ActionIcon variant="default" size="lg" radius="md" aria-label="Appearance">
            <IconPalette size={18} stroke={1.5} />
          </ActionIcon>
        </Tooltip>
      </Menu.Target>

      <Menu.Dropdown>
        <Menu.Label>Theme</Menu.Label>
        {availableThemes.map((theme) => (
          <Menu.Item
            key={theme.value}
            // A choice of one: Mantine sets role="menuitem", which cannot say
            // which theme is on; the root keeps the button but says it.
            renderRoot={(props) => <button {...props} role="menuitemradio" aria-checked={currentTheme === theme.value} />}
            leftSection={<Swatch colors={theme.swatch} />}
            rightSection={currentTheme === theme.value ? check : null}
            onClick={(event) => setTheme(theme.value, changeOrigin(event))}
          >
            {theme.label}
          </Menu.Item>
        ))}

        <Menu.Divider />

        <Menu.Label>Size</Menu.Label>
        {availableDensities.map((density) => (
          <Menu.Item
            key={density.value}
            renderRoot={(props) => <button {...props} role="menuitemradio" aria-checked={currentDensity === density.value} />}
            rightSection={currentDensity === density.value ? check : null}
            onClick={() => setDensity(density.value)}
          >
            {density.label}
          </Menu.Item>
        ))}
      </Menu.Dropdown>
    </Menu>
  );
}
