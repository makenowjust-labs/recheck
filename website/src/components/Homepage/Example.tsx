import clsx from 'clsx';
import React from 'react';

import { DiagnosticsRows } from '../Playground/CheckResult';
import { encode } from '../Playground/permalink';
import playgroundStyles from '../Playground/Playground.module.css';

import example from './example.json';
import styles from './Homepage.module.css';
import PageLink from './PageLink';

import type { DiagnosticsSnapshot } from '../Playground/permalink';

const PLAYGROUND_URL = `/playground/#${encode({ v: 1, input: example.input }, 'input')}`;

/** Shows an example of a result, with the link to the Playground with its input. */
const Example: React.FC = () => (
  <div className={clsx('card', styles.example)}>
    <div className="card__header">
      <h3 className={playgroundStyles.cardHeading}>ReDoS check</h3>
    </div>
    <div className={clsx('card__body', playgroundStyles.cardBody)}>
      <div className={playgroundStyles.resultValue}>
        <pre>{example.input}</pre>
      </div>
    </div>
    <div className="card__header">
      <h3 className={playgroundStyles.cardHeading}>Result</h3>
    </div>
    <div className={clsx('card__body', playgroundStyles.cardBody)}>
      <DiagnosticsRows result={example.result as DiagnosticsSnapshot} repairUrl={null} />
    </div>
    <div className={clsx('card__footer', styles.exampleFooter)}>
      <PageLink to={PLAYGROUND_URL} data-noBrokenLinkCheck>
        Open in the Playground
      </PageLink>
    </div>
  </div>
);

export default Example;
