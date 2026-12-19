import { ViewTransition, type ViewTransitionProps } from 'react';
import { useFancyMotion } from './useFancyMotion';
import './motion.css';

// React's <ViewTransition> (native View Transitions, React 19.3) for
// Vision. React only animates updates that run as a transition
// (router navigations, startTransition) and only inside these boundaries;
// everything else, polling included, updates as before. In the flat themes
// and with reduced motion the boundary stays but does nothing: swapping it
// for a fragment would change the element type and remount everything
// below on a theme switch.
export function Motion(props: ViewTransitionProps) {
  const fancy = useFancyMotion();
  if (fancy) return <ViewTransition {...props} />;
  return <ViewTransition default="none" enter="none" exit="none" update="none" share="none">{props.children}</ViewTransition>;
}
