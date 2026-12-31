import Link from '@docusaurus/Link';
import React from 'react';

import styles from './Homepage.module.css';
import PageLink from './PageLink';
import Recheck from './Recheck';

const DIALECTS = [
  { name: 'JavaScript', engine: 'RegExp', page: 'javascript' },
  { name: 'Python', engine: 're', page: 'python' },
  { name: 'Python regex', engine: 'regex', page: 'python-regex' },
  { name: 'Ruby', engine: 'Regexp', page: 'ruby' },
  { name: 'Java', engine: 'java.util.regex', page: 'java' },
  { name: '.NET', engine: 'Regex', page: 'dotnet' },
  { name: 'Perl', engine: 'm//', page: 'perl' },
  { name: 'PCRE', engine: 'preg_*', page: 'pcre' },
  { name: 'ICU', engine: 'uregex_*', page: 'icu' },
  { name: 'Boost.Regex', engine: 'boost::regex', page: 'boost-regex' },
];

const Dialects: React.FC = () => (
  <section className={styles.section}>
    <div className="container">
      <h2>Dialects of regular expressions</h2>
      <p>
        Regular expressions come in different dialects, depending on the programming language or library. A regular
        expression that is safe in one dialect can be vulnerable in another, so <Recheck /> follows the syntax and
        behavior of the dialect you choose.
      </p>
      <ul className={styles.dialects}>
        {DIALECTS.map(({ name, engine, page }) => (
          <li key={page}>
            <Link className={styles.dialect} to={`/docs/usage/dialects/${page}`}>
              <span>{name}</span>
              <code>{engine}</code>
            </Link>
          </li>
        ))}
      </ul>
      <PageLink to="/docs/usage/dialects">Dialects</PageLink>
    </div>
  </section>
);

export default Dialects;
