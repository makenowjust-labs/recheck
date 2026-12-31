import Link from '@docusaurus/Link';
import React from 'react';

import styles from './Playground.module.css';

type Props = {
  /** The id of the input. */
  id: string;
  title: string;
  /** The page on the input, whose name is for the screen readers. */
  details?: { to: string; name: string };
  children: React.ReactNode;
};

export const DetailsLink: React.FC<{ to: string; name: string }> = ({ to, name }) => (
  <Link
    className={styles.details}
    to={to}
    aria-label={`Details of ${name}`}
    title={`Details of ${name}`}
    target="_blank"
    rel="noopener noreferrer"
  >
    <svg viewBox="0 0 24 24" width="16" height="16" aria-hidden="true">
      <g fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round">
        <circle cx="12" cy="12" r="9" />
        <path d="M12 11v6M12 7.5v.01" />
      </g>
    </svg>
  </Link>
);

/** Field is an input with its label above, among the ones under the regular expression. */
const Field: React.FC<Props> = ({ id, title, details, children }) => (
  <div>
    <div className={styles.fieldTitle}>
      <label htmlFor={id}>{title}</label>
      {details === undefined ? null : <DetailsLink {...details} />}
    </div>
    {children}
  </div>
);

export default Field;
