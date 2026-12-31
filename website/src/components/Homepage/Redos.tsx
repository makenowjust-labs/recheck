import Link from '@docusaurus/Link';
import clsx from 'clsx';
import React from 'react';

import GrowthChart from './GrowthChart';
import styles from './Homepage.module.css';
import PageLink from './PageLink';

const Redos: React.FC = () => (
  <section className={styles.section}>
    <div className={clsx('container', styles.redos)}>
      <div>
        <h2>What is ReDoS?</h2>
        <p>
          Most regex engines use <strong>backtracking</strong>: when one choice fails, they go back and try another. For
          some regular expressions, the number of combinations to try becomes huge on certain inputs, and when there is
          no match, the engine has to try all of them.
        </p>
        <p>
          With <code>{String.raw`/^(\w+\s?)+$/`}</code>, each additional character doubles the time, so an attacker can
          take down your service with a short string. This attack is called <strong>ReDoS</strong> (regular expression
          denial of service).
        </p>
        <p>
          Slow regular expressions have taken down{' '}
          <Link to="https://stackstatus.net/post/147710624694/outage-postmortem-july-20-2016">
            Stack Overflow (2016)
          </Link>{' '}
          and{' '}
          <Link to="https://blog.cloudflare.com/details-of-the-cloudflare-outage-on-july-2-2019/">
            Cloudflare (2019)
          </Link>
          .
        </p>
        <PageLink to="/docs/intro">Introduction</PageLink>
      </div>
      <GrowthChart />
    </div>
  </section>
);

export default Redos;
