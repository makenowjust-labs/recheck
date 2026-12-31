import Link from '@docusaurus/Link';
import Layout from '@theme/Layout';
import clsx from 'clsx';
import React from 'react';

import styles from './PlaygroundPage.module.css';

const PAGES = [
  { label: 'Check', to: '/playground/' },
  { label: 'Repair', to: '/playground/repair/' },
];

type Props = {
  title: string;
  description: string;
  /** The label of the page in the tabs. */
  label: string;
  children: React.ReactNode;
};

const PlaygroundPage: React.FC<Props> = ({ title, description, label, children }) => (
  <Layout title={title} description={description}>
    <header className={clsx('hero hero--dark', styles.header)}>
      <div className="container">
        <h1 className="hero__title">Playground</h1>
        <p className="hero__subtitle">{description}</p>
      </div>
    </header>
    <main>
      <div className="container margin-top--md">
        <nav className="tabs" aria-label="Playground pages">
          {PAGES.map((page) => (
            <Link
              key={page.label}
              className={clsx('tabs__item', page.label === label && 'tabs__item--active')}
              aria-current={page.label === label ? 'page' : undefined}
              to={page.to}
            >
              {page.label}
            </Link>
          ))}
        </nav>
        <div className={clsx('alert alert--success margin-top--md', styles.localNote)} role="note">
          <strong>Your regular expressions are never sent to a server.</strong> Everything runs in your browser.
        </div>
      </div>
      {children}
    </main>
  </Layout>
);

export default PlaygroundPage;
