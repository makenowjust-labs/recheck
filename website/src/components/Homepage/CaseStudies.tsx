import Link from '@docusaurus/Link';
import React from 'react';

import styles from './Homepage.module.css';
import PageLink from './PageLink';
import Recheck from './Recheck';

const CaseStudies: React.FC = () => (
  <section className={styles.section}>
    <div className="container">
      <h2>recheck in practice</h2>
      <div className={styles.features}>
        <div>
          <h3 className={styles.figure}>
            <Link to="/docs/case-studies#vulnerabilities-found-with-recheck">20+</Link>
            vulnerabilities found in open source projects
          </h3>
          <p>
            <Recheck /> found ReDoS vulnerabilities in Rails, Rack, Nokogiri, markdown-it, marked, Valibot, three.js,
            highlight.js and more.
          </p>
        </div>
        <div>
          <h3 className={styles.figure}>
            <Link to="https://www.npmjs.com/package/recheck">7M+</Link>
            npm downloads a month
          </h3>
          <p>
            Zod, marked and path-to-regexp check their own regular expressions with <Recheck />. core-js and
            markdownlint lint their code with <code>eslint-plugin-redos</code>.
          </p>
        </div>
      </div>
      <PageLink to="/docs/case-studies">Case Studies</PageLink>
    </div>
  </section>
);

export default CaseStudies;
