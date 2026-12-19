import { ActionIcon, Box, ScrollArea, Tabs } from '@mantine/core';
import { useMediaQuery, useReducedMotion } from '@mantine/hooks';
import { IconChevronLeft, IconChevronRight, type Icon } from '@tabler/icons-react';
import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import { useIsFlat, useIsMono } from '../context/ThemeContext';
import './WorkspaceTabBar.css';

// Tab colours of the Vision theme; the flat themes show neutral tabs.
const GLOW: Record<string, { glow: string; bg: string; border: string; textActive: string; icon?: string }> = {
  blue:   { glow: 'rgba(34, 139, 230, 0.45)', bg: 'rgba(34, 139, 230, 0.18)', border: 'rgba(34, 139, 230, 0.6)', textActive: '#fff' },
  cyan:   { glow: 'rgba(21, 170, 191, 0.45)', bg: 'rgba(21, 170, 191, 0.18)', border: 'rgba(21, 170, 191, 0.6)', textActive: '#fff' },
  yellow: { glow: 'rgba(250, 176, 5, 0.45)',  bg: 'rgba(250, 176, 5, 0.18)',  border: 'rgba(250, 176, 5, 0.6)',  textActive: '#fff' },
  green:  { glow: 'rgba(64, 192, 87, 0.45)',  bg: 'rgba(64, 192, 87, 0.18)',  border: 'rgba(64, 192, 87, 0.6)',  textActive: '#fff' },
  gray:   { glow: 'rgba(173, 181, 189, 0.40)', bg: 'rgba(173, 181, 189, 0.15)', border: 'rgba(173, 181, 189, 0.55)', textActive: '#fff' },
  violet: { glow: 'rgba(121, 80, 242, 0.45)', bg: 'rgba(121, 80, 242, 0.18)', border: 'rgba(121, 80, 242, 0.6)', textActive: '#fff' },
  teal:   { glow: 'rgba(18, 184, 134, 0.45)', bg: 'rgba(18, 184, 134, 0.18)', border: 'rgba(18, 184, 134, 0.6)', textActive: '#fff' },
  red:    { glow: 'rgba(250, 82, 82, 0.45)',  bg: 'rgba(250, 82, 82, 0.18)',  border: 'rgba(250, 82, 82, 0.6)',  textActive: '#fff' },
  indigo: { glow: 'rgba(92, 124, 250, 0.45)', bg: 'rgba(92, 124, 250, 0.18)', border: 'rgba(92, 124, 250, 0.6)', textActive: '#fff' },
  orange: { glow: 'rgba(253, 126, 20, 0.45)', bg: 'rgba(253, 126, 20, 0.18)', border: 'rgba(253, 126, 20, 0.6)', textActive: '#fff' },
  grape:  { glow: 'rgba(190, 75, 219, 0.45)', bg: 'rgba(190, 75, 219, 0.18)', border: 'rgba(190, 75, 219, 0.6)', textActive: '#fff' },
  pink:   { glow: 'rgba(230, 73, 128, 0.45)', bg: 'rgba(230, 73, 128, 0.18)', border: 'rgba(230, 73, 128, 0.6)', textActive: '#fff' },
  lime:   { glow: 'rgba(130, 201, 30, 0.45)', bg: 'rgba(130, 201, 30, 0.18)', border: 'rgba(130, 201, 30, 0.6)', textActive: '#fff' },
};

const glowOf = (color: string) => GLOW[color] ?? GLOW.blue;

type TabBarItem = { id: string; label: string; icon: Icon; color: string };

// The workspace tab bar: glass frame, per-tab colours, scroll fades and arrows, and
// scrolling the active tab into view. Hover and scroll state live here, not in
// the Cbftp shell, so moving the mouse across the tabs never re-renders the
// page content below (Dashboard, Monitor, ...).
export function WorkspaceTabBar({ tabs, activeTab, onChange }: {
  tabs: readonly TabBarItem[];
  activeTab: string;
  onChange: (value: string | null) => void;
}) {
  const [hoveredTab, setHoveredTab] = useState<string | null>(null);
  const tabsViewportRef = useRef<HTMLDivElement>(null);
  const tabRefs = useRef<Record<string, HTMLButtonElement | null>>({});
  const [tabScroll, setTabScroll] = useState({ left: false, right: false });
  const reduceMotion = useReducedMotion();
  const isFlat = useIsFlat();
  const isMono = useIsMono();
  // Read synchronously: the tabs are measured right after mounting.
  const isMobile = useMediaQuery('(max-width: 767px)', false, { getInitialValueInEffect: false });
  const navRadius = isMobile ? '12px' : '16px';

  // Vision: the highlight of the active tab is one element under the tabs
  // that glides to the newly chosen tab and takes its colour. The flat themes
  // and reduced motion mark the active tab itself, without motion.
  const glide = !isFlat && !reduceMotion;
  const tabsRootRef = useRef<HTMLDivElement>(null);
  const indicatorRef = useRef<HTMLDivElement>(null);
  const lastActive = useRef(activeTab);
  const placeIndicator = useCallback((animate: boolean) => {
    const el = indicatorRef.current;
    const root = tabsRootRef.current;
    const tab = tabRefs.current[activeTab];
    if (!el || !root || !tab) return;
    const rootBox = root.getBoundingClientRect();
    const tabBox = tab.getBoundingClientRect();
    // A hovered tab is lifted by 1px and still settles when it is chosen;
    // without the lift the highlight would stay 1px high.
    const lift = new DOMMatrixReadOnly(getComputedStyle(tab).transform);
    // Glide only on a change of tab, never from a freshly mounted indicator;
    // a resize or a font swap just moves it.
    const glideNow = animate && el.dataset.placed !== undefined;
    el.dataset.placed = '';
    if (glideNow) el.dataset.glide = '';
    else delete el.dataset.glide;
    el.style.transform = `translate(${tabBox.left - lift.m41 - rootBox.left}px, ${tabBox.top - lift.m42 - rootBox.top}px)`;
    el.style.width = `${tabBox.width}px`;
    el.style.height = `${tabBox.height}px`;
  }, [activeTab]);
  const placeRef = useRef(placeIndicator);
  useEffect(() => { placeRef.current = placeIndicator; }, [placeIndicator]);
  useLayoutEffect(() => {
    const changed = lastActive.current !== activeTab;
    lastActive.current = activeTab;
    if (glide) placeIndicator(changed);
  }, [glide, activeTab, placeIndicator]);

  const updateTabScroll = useCallback(() => {
    const viewport = tabsViewportRef.current;
    if (!viewport) return;
    const maxScroll = Math.max(0, viewport.scrollWidth - viewport.clientWidth);
    const left = viewport.scrollLeft > 2;
    const right = viewport.scrollLeft < maxScroll - 2;
    setTabScroll((current) => current.left === left && current.right === right
      ? current
      : { left, right });
  }, []);

  const scrollTabs = useCallback((direction: -1 | 1) => {
    const viewport = tabsViewportRef.current;
    if (!viewport) return;
    viewport.scrollBy({
      left: direction * Math.max(220, viewport.clientWidth * 0.6),
      behavior: reduceMotion ? 'auto' : 'smooth',
    });
  }, [reduceMotion]);

  // Scrolls the active tab into view (narrow bars scroll sideways).
  const revealActive = useCallback((smooth: boolean) => {
    const viewport = tabsViewportRef.current;
    const tab = tabRefs.current[activeTab];
    if (!viewport || !tab) return;
    const edgePadding = 48;
    // Measured against the viewport: each tab sits in its own positioned cell,
    // so offsetLeft would be relative to that cell.
    const tabLeft = tab.getBoundingClientRect().left - viewport.getBoundingClientRect().left + viewport.scrollLeft;
    const tabRight = tabLeft + tab.offsetWidth;
    const viewLeft = viewport.scrollLeft;
    const viewRight = viewLeft + viewport.clientWidth;
    const behavior = smooth && !reduceMotion ? 'smooth' : 'auto';
    if (tabLeft < viewLeft + edgePadding) {
      viewport.scrollTo({ left: Math.max(0, tabLeft - edgePadding), behavior });
    } else if (tabRight > viewRight - edgePadding) {
      viewport.scrollTo({ left: tabRight - viewport.clientWidth + edgePadding, behavior });
    }
  }, [activeTab, reduceMotion]);
  const revealRef = useRef(revealActive);
  useEffect(() => { revealRef.current = revealActive; }, [revealActive]);

  useEffect(() => {
    const viewport = tabsViewportRef.current;
    if (!viewport) return;
    const content = viewport.firstElementChild;
    // Tabs change size after mounting (web fonts, phone layout): keep the active one in view.
    const observer = new ResizeObserver(() => {
      updateTabScroll();
      revealRef.current(false);
      placeRef.current(false);
    });
    observer.observe(viewport);
    if (content) observer.observe(content);
    // A web font can move the tabs without resizing the bar.
    Object.values(tabRefs.current).forEach((tab) => { if (tab) observer.observe(tab); });
    void document.fonts?.ready.then(() => placeRef.current(false));
    viewport.addEventListener('scroll', updateTabScroll, { passive: true });
    updateTabScroll();
    return () => {
      observer.disconnect();
      viewport.removeEventListener('scroll', updateTabScroll);
    };
  }, [updateTabScroll]);

  useEffect(() => {
    const frame = requestAnimationFrame(() => revealActive(true));
    return () => cancelAnimationFrame(frame);
  }, [revealActive, isMobile]);

  return (
    <Box
      className="workspace-tabbar"
      mb="sm"
      style={{
        background: 'var(--gradient-main)',
        // Frosted glass is Vision only; the flat themes sit on a solid surface.
        ...(isFlat ? null : {
          backdropFilter: 'blur(var(--fx-blur)) saturate(180%)',
          WebkitBackdropFilter: 'blur(var(--fx-blur)) saturate(180%)',
        }),
        borderRadius: navRadius,
        padding: 0,
        border: '1px solid var(--border)',
        boxShadow: isFlat ? 'none' : 'var(--shadow-lg, 0 12px 40px rgba(0,0,0,0.15))',
        position: 'relative',
        overflow: 'hidden',
      }}
    >
      <ScrollArea
        viewportRef={tabsViewportRef}
        type="auto"
        scrollbarSize={6}
        offsetScrollbars
        style={{ width: '100%' }}
        classNames={{ scrollbar: 'hv-scrollbar' }}
      >
        <Tabs
          ref={tabsRootRef}
          id="workspace-tabs"
          value={activeTab}
          onChange={onChange}
          variant="unstyled"
          classNames={{ list: 'workspace-tab-grid' }}
          styles={{
            // The root holds the gliding highlight (Vision) under the list.
            root: { background: 'transparent', position: 'relative' },
            list: {
              position: 'relative',
              zIndex: 1,
              // Layout (one scrolling row or an even grid) lives in WorkspaceTabBar.css.
              // The padding sits inside the scroll area so the tab shadow is not clipped.
              padding: isMobile ? '0.55rem 0.85rem' : '0.4rem 0.8rem',
            },
            tab: {
              // Desktop tabs are compact (the bar is two rows tall there, so
              // every rem counts twice); phones keep the larger touch target.
              height: isMobile ? '2.85rem' : '2.3rem',
              // Keep typography and the deliberate icon/label rhythm intact;
              // trimming only the outer desktop padding saves space across 13 tabs.
              padding: isMobile ? '0 1.05rem' : '0 var(--workspace-tab-px, 0.85rem)',
              fontSize: '0.95rem',
              fontWeight: 'var(--fw-bold)',
              letterSpacing: '0.01em',
              borderRadius: '0.85rem',
              border: '1px solid transparent',
              cursor: 'pointer',
              display: 'inline-flex',
              alignItems: 'center',
              justifyContent: 'center',
              gap: isMobile ? '0.55rem' : '0.45rem',
              // Only Vision lifts and glows its tabs; the flat tabs just recolour.
              willChange: isFlat ? undefined : 'transform, box-shadow, background-color',
              transition: [
                'transform 0.25s cubic-bezier(0.2, 0, 0.2, 1)',
                'box-shadow 0.3s cubic-bezier(0.2, 0, 0.2, 1)',
                'background-color 0.25s ease',
                'border-color 0.25s ease',
                'color 0.25s ease',
              ].join(', '),
            }
          }}
          className="glass-tabs-list"
        >
          <Tabs.List aria-label="slFtp workspace">
            {tabs.map((tab) => {
              const isActive = activeTab === tab.id;
              const isHovered = hoveredTab === tab.id;
              const glow = glowOf(tab.color);
              // Dark and Light: neutral tabs, the active one on a raised surface
              // with its icon in the accent. Graphite: the same flat tabs in each
              // tab's colour. Vision: each tab glows in its colour.
              const flatTab = {
                backgroundColor: isActive ? (isMono ? 'var(--bg-active)' : glow.bg) : isHovered ? 'var(--bg-hover)' : 'transparent',
                borderColor: isActive ? (isMono ? 'var(--border-strong)' : glow.border) : 'transparent',
                color: isActive || isHovered ? 'var(--text-primary)' : 'var(--text-secondary)',
              };

              return (
                <div key={tab.id} className="workspace-tab-cell">
                <Tabs.Tab
                  ref={(node) => { tabRefs.current[tab.id] = node; }}
                  value={tab.id}
                  onMouseEnter={() => setHoveredTab(tab.id)}
                  onMouseLeave={() => setHoveredTab(null)}
                  style={isFlat ? flatTab : {
                    // With the gliding highlight the active tab itself stays clear.
                    backgroundColor: isActive
                      ? (glide ? 'transparent' : glow.bg)
                      : isHovered
                        ? 'rgba(255, 255, 255, 0.045)'
                        : 'transparent',

                    borderColor: isActive
                      ? (glide ? 'transparent' : glow.border)
                      : isHovered
                        ? 'rgba(255, 255, 255, 0.08)'
                        : 'transparent',

                    color: isActive
                      ? glow.textActive
                      : isHovered
                        ? '#f8fafc'
                        : '#cbd5e1',

                    transform: isHovered && !isActive ? 'translateY(-1px)' : 'translateY(0)',

                    // The active tab glows in its colour, once and close to the
                    // tab, under a fine light edge; hover is light, not glow.
                    boxShadow: isActive
                      ? (glide ? 'none' : `inset 0 1px 0 rgba(255,255,255,0.1), 0 6px 16px -6px ${glow.glow}`)
                      : isHovered
                        ? 'inset 0 1px 0 rgba(255,255,255,0.05)'
                        : 'none',
                  }}
                >
                  <tab.icon
                    size={isMobile ? '1.3rem' : '1.1rem'}
                    stroke={!isFlat && (isActive || isHovered) ? 2 : 1.5}
                    style={{
                      color: isFlat
                        ? (isMono
                          ? (isActive ? 'var(--accent)' : 'var(--text-muted)')
                          : `var(--mantine-color-${tab.color}-${isActive || isHovered ? 4 : 6})`)
                        : isActive
                        ? glow.textActive
                        : isHovered
                          ? '#fff'
                          : (glow.icon ?? `var(--mantine-color-${tab.color}-6)`),
                      filter: isFlat
                        ? 'none'
                        : isActive
                          ? 'drop-shadow(0 2px 4px rgba(0,0,0,0.1))'
                          : 'none',
                      transition: 'color 0.2s ease, filter 0.2s ease',
                      flexShrink: 0,
                      verticalAlign: 'middle',
                      marginRight: '0.32rem',
                    }}
                  />

                  <span style={{
                    transition: 'opacity 0.2s ease, text-shadow 0.2s ease',
                    opacity: isActive ? 1 : isHovered ? 1 : 0.95,
                    whiteSpace: 'nowrap',
                    lineHeight: 1,
                    verticalAlign: 'middle',
                  }}>
                    {tab.label}
                  </span>
                </Tabs.Tab>
                </div>
              );
            })}
          </Tabs.List>
          {glide && (() => {
            const active = tabs.find((t) => t.id === activeTab);
            const glow = glowOf(active?.color ?? 'blue');
            return (
              <div
                ref={indicatorRef}
                aria-hidden="true"
                className="workspace-tab-indicator"
                style={{
                  backgroundColor: glow.bg,
                  borderColor: glow.border,
                  boxShadow: `inset 0 1px 0 rgba(255,255,255,0.1), 0 6px 16px -6px ${glow.glow}`,
                }}
              />
            );
          })()}
        </Tabs>
      </ScrollArea>

      {tabScroll.left && (
        <Box
          aria-hidden="true"
          style={{
            position: 'absolute', inset: '0 auto 6px 0', width: isMobile ? 30 : 58,
            background: 'linear-gradient(90deg, var(--bg-primary), transparent)',
            pointerEvents: 'none', zIndex: 2,
          }}
        />
      )}
      {tabScroll.right && (
        <Box
          aria-hidden="true"
          style={{
            position: 'absolute', inset: '0 0 6px auto', width: isMobile ? 30 : 58,
            background: 'linear-gradient(270deg, var(--bg-primary), transparent)',
            pointerEvents: 'none', zIndex: 2,
          }}
        />
      )}
      {!isMobile && tabScroll.left && (
        <ActionIcon
          aria-label="Scroll tabs left"
          variant="light"
          color="gray"
          radius="xl"
          size="sm"
          onClick={() => scrollTabs(-1)}
          style={{
            position: 'absolute', left: 8, top: '50%', transform: 'translateY(-50%)',
            zIndex: 3, border: '1px solid var(--border)', boxShadow: 'var(--shadow-sm)',
          }}
        >
          <IconChevronLeft size={16} />
        </ActionIcon>
      )}
      {!isMobile && tabScroll.right && (
        <ActionIcon
          aria-label="Scroll tabs right"
          variant="light"
          color="gray"
          radius="xl"
          size="sm"
          onClick={() => scrollTabs(1)}
          style={{
            position: 'absolute', right: 8, top: '50%', transform: 'translateY(-50%)',
            zIndex: 3, border: '1px solid var(--border)', boxShadow: 'var(--shadow-sm)',
          }}
        >
          <IconChevronRight size={16} />
        </ActionIcon>
      )}
    </Box>
  );
}
