import Link from '@docusaurus/Link';
import React from 'react';

import styles from './Homepage.module.css';

/** The link from a section to the page that tells more. */
const PageLink: React.FC<React.ComponentProps<typeof Link>> = ({ children, ...props }) => (
  <p className={styles.pageLink}>
    <Link {...props}>
      {children} <span aria-hidden="true">→</span>
    </Link>
  </p>
);

export default PageLink;
