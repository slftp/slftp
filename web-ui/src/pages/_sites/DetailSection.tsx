import type { ReactNode } from 'react';
import type { Icon } from '@tabler/icons-react';
import './Sites.css';

export type SectionTone = 'primary' | 'success' | 'info' | 'warning';

// One block of the site dialogs: a tinted icon chip, a title and the content.
// Deliberately without hover effects: the dialogs are work surfaces.
export function DetailSection({ icon: SectionIcon, title, description, tone = 'primary', aside, children }: {
  icon: Icon;
  title: string;
  /** One line under the title. */
  description?: string;
  tone?: SectionTone;
  /** Optional content on the right of the title row. */
  aside?: ReactNode;
  children: ReactNode;
}) {
  return (
    <section className="st-section" data-tone={tone}>
      <header className="st-section-head">
        <span className="st-chip" aria-hidden="true"><SectionIcon size={17} /></span>
        <div className="st-section-text">
          <h3 className="st-section-title">{title}</h3>
          {description && <p className="st-section-desc">{description}</p>}
        </div>
        {aside && <span className="st-section-aside">{aside}</span>}
      </header>
      {children}
    </section>
  );
}
