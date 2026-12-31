import clsx from 'clsx';
import React from 'react';

import demoStyles from '../Demo/Demo.module.css';
import { DiagnosticsRows } from '../Demo/DemoResult';
import { encode } from '../Demo/permalink';

import example from './example.json';
import styles from './Homepage.module.css';
import PageLink from './PageLink';

import type { DiagnosticsSnapshot, Snapshot } from '../Demo/permalink';

const SNAPSHOT = example as Snapshot;
const PERMALINK = `/playground/#${encode(SNAPSHOT)}`;

/** Drops the version from the runtime of the runtime attack. */
const dropRuntimeVersion = (result: DiagnosticsSnapshot): DiagnosticsSnapshot => {
  if (result.status !== 'vulnerable' || result.runtimeAttack === undefined) return result;
  const runtime = result.runtimeAttack.runtime.replace(/ .*$/, '');
  return { ...result, runtimeAttack: { ...result.runtimeAttack, runtime } };
};

/** Shows a result recorded on the Playground, with the link to it. */
const Example: React.FC = () => (
  <div className={clsx('card', styles.example)}>
    <div className="card__header">
      <h3 className={demoStyles.cardHeading}>ReDoS check</h3>
    </div>
    <div className={clsx('card__body', demoStyles.cardBody)}>
      <div className={demoStyles.resultValue}>
        <pre>{SNAPSHOT.input}</pre>
      </div>
    </div>
    <div className="card__header">
      <h3 className={demoStyles.cardHeading}>Result</h3>
    </div>
    <div className={clsx('card__body', demoStyles.cardBody)}>
      <DiagnosticsRows result={dropRuntimeVersion(SNAPSHOT.result)} repairUrl={null} />
    </div>
    <div className={clsx('card__footer', styles.exampleFooter)}>
      <PageLink to={PERMALINK} data-noBrokenLinkCheck>
        Open in the Playground
      </PageLink>
    </div>
  </div>
);

export default Example;
