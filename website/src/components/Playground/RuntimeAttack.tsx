import React from 'react';
import { useFormContext } from 'react-hook-form';

import Checkbox from '../form/Checkbox';
import NumberInput from '../form/NumberInput';
import { formatBuild, isAtLeast } from './builds';
import { DetailsLink } from './Field';
import { DIALECT_TITLES, dialectOf, paramsOf } from './params';
import styles from './Playground.module.css';

import type { Build } from './builds';

// The first release whose browser build runs the runtime attacks, which is the one after 5.0.0-beta.2.
const BROWSER_VERSION = '5.0.0-beta.3';

/** Returns why the build does not run the runtime attack of the dialect in the browser, or `null` if it does. */
export const unavailabilityOf = (build: Build, dialect: string, dialects: string[]): string | null => {
  if (!isAtLeast(build, BROWSER_VERSION)) return `recheck ${formatBuild(build)} does not run it in the browser.`;
  if (!dialects.includes(dialect)) return `The Playground has no engine for ${DIALECT_TITLES[dialect] ?? dialect}.`;
  return null;
};

type Props = {
  build: Build;
  /** The dialects whose engines the browser has. */
  dialects: string[];
  running: boolean;
};

/** RuntimeAttack is the inputs to turn on the runtime-attack verification, or tells why the browser does not run it. */
const RuntimeAttack: React.FC<Props> = ({ build, dialects, running }) => {
  const { watch } = useFormContext();
  const dialect = dialectOf({ dialect: watch('dialect') }, build);
  const enabled = watch('runtimeAttack') === 'true';
  const timeout = paramsOf(build, dialect).find(({ name }) => name === 'runtimeAttackTimeout');
  if (timeout === undefined) return null;

  const unavailable = unavailabilityOf(build, dialect, dialects);
  return (
    <div className={styles.runtimeAttack}>
      <div className={styles.runtimeAttackSwitch}>
        <Checkbox id="runtimeAttack" name="runtimeAttack" disabled={running || unavailable !== null} />
        <label htmlFor="runtimeAttack">Verify the attacks on the real engine</label>
        <DetailsLink to="/docs/diagnostics/runtime-attack-verification" name="Runtime-Attack Verification" />
      </div>
      {unavailable !== null ? (
        <span className={styles.runtimeAttackNote}>{unavailable}</span>
      ) : enabled ? (
        <div className={styles.runtimeAttackTimeout}>
          <label htmlFor="runtimeAttackTimeout">Matching timeout (ms)</label>
          <NumberInput
            id="runtimeAttackTimeout"
            name="runtimeAttackTimeout"
            defaultValue={timeout.defaultValue}
            step={100}
            disabled={running}
          />
        </div>
      ) : null}
    </div>
  );
};

export default RuntimeAttack;
