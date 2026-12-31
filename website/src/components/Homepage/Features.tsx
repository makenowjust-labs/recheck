import React from 'react';

import styles from './Homepage.module.css';
import PageLink from './PageLink';
import Recheck from './Recheck';

type Feature = {
  title: string;
  description: React.ReactNode;
  link: { label: string; to: string };
};

const FEATURES: Feature[] = [
  {
    title: 'Evidence, not just a warning',
    description: (
      <>
        <Recheck /> reports an attack string, the time complexity, and the slow part of the regular expression, so you
        can see how serious the problem is.
      </>
    ),
    link: { label: 'Diagnostics', to: '/docs/usage/diagnostics' },
  },
  {
    title: 'Precise on real-world patterns',
    description: (
      <>
        With automata theory, <Recheck /> works out how the matching time grows for almost every regular expression in
        real code. When a regular expression is too complex for this analysis, <Recheck /> searches for an attack string
        by fuzzing instead.
      </>
    ),
    link: { label: 'Internals', to: '/docs/category/internals' },
  },
  {
    title: 'Confirmed on the real engine',
    description: (
      <>
        Optimizations in a regex engine can make an attack harmless. <Recheck /> can run each attack string on the
        engine you use and report only the attacks that work.
      </>
    ),
    link: { label: 'Runtime-Attack Verification', to: '/docs/usage/runtime-attack-verification' },
  },
  {
    title: 'Fits how you match',
    description: (
      <>
        The same regular expression can be safe for a full match but slow for a search. Tell <Recheck /> how your
        program uses it, and <Recheck /> checks that case.
      </>
    ),
    link: { label: 'Usage of the Pattern', to: '/docs/usage/dialects#usage-of-the-pattern' },
  },
];

const Features: React.FC = () => (
  <section className={styles.section}>
    <div className="container">
      <h2>Why recheck?</h2>
      <div className={styles.features}>
        {FEATURES.map(({ title, description, link }) => (
          <div key={title}>
            <h3>{title}</h3>
            <p>{description}</p>
            <PageLink to={link.to}>{link.label}</PageLink>
          </div>
        ))}
      </div>
    </div>
  </section>
);

export default Features;
