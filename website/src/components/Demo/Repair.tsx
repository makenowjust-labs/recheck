import Link from '@docusaurus/Link';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import React from 'react';
import { FormProvider } from 'react-hook-form';

import Select from '../form/Select';
import { availableBuilds, isAtLeast } from './builds';
import styles from './Demo.module.css';
import DemoAlerts from './DemoAlerts';
import DemoInput from './DemoInput';
import { differencesOfRepairs, makeRepairSnapshot } from './permalink';
import RepairResult, { KEEP_LABELS } from './RepairResult';
import { useLog } from './useLog';
import { useRun } from './useRun';

import type { Keep } from './permalink';

// The first release that has `repair`, which is the one after 5.0.0-beta.4.
const REPAIR_VERSION = '5.0.0-beta.5';

const keepOf = (values: Record<string, unknown>): Keep => String(values['keep']) as Keep;

const Repair: React.FC = () => {
  const { siteConfig } = useDocusaurusContext();
  const builds = React.useMemo(
    () => availableBuilds(siteConfig.customFields ?? {}).filter((build) => isAtLeast(build, REPAIR_VERSION)),
    [siteConfig.customFields],
  );
  const { log, clearLog, loggerOf } = useLog();

  const { methods, build, defaultBuild, running, current, currentUrl, recorded, recordedUrl, error, run, cancel } =
    useRun({
      mode: 'repair',
      builds,
      ownValues: (snapshot) => ({ keep: snapshot?.keep ?? 'all' }),
      onStart: clearLog,
      run: (checker, { source, flags }, { params, values }, signal) =>
        checker.repair!(source, flags, { ...params, keep: keepOf(values), logger: loggerOf(params), signal }),
      makeSnapshot: ({ build, input, params, values }, record) =>
        makeRepairSnapshot({ build, input, params, keep: keepOf(values), ...record }),
    });

  const differences =
    recorded === null || current === null ? null : differencesOfRepairs(recorded.result, current.result);

  return (
    <FormProvider {...methods}>
      <div className="container">
        <DemoAlerts build={build} recordedBuild={recorded?.build ?? null} error={error} action="Repair" />

        <DemoInput
          mode="repair"
          action="Repair"
          running={running}
          run={run}
          cancel={cancel}
          builds={builds}
          build={build}
          defaultBuild={defaultBuild}
        >
          <div className={`margin-top--sm ${styles.keep}`}>
            <label htmlFor="keep">Keep</label>
            <div className={styles.keepSelect}>
              <Select
                id="keep"
                name="keep"
                values={Object.keys(KEEP_LABELS)}
                labels={KEEP_LABELS}
                defaultValue="all"
                disabled={running}
              />
            </div>
          </div>
        </DemoInput>

        {!running && current === null && recorded === null ? (
          <p>
            The repair suggests a better regular expression for a vulnerable one, keeping what you choose of the
            matches (see <Link to="/docs/usage/repair">Repair</Link>).
          </p>
        ) : null}

        {running || current !== null ? (
          <RepairResult snapshot={current} log={log} permalink={currentUrl}>
            {differences === null ? null : differences.length === 0 ? (
              <div className="alert alert--success margin-bottom--md">The result matches the recorded one.</div>
            ) : (
              <div className="alert alert--warning margin-bottom--md">
                The result differs from the recorded one in: {differences.join(', ')}
              </div>
            )}
          </RepairResult>
        ) : null}

        {recorded !== null ? <RepairResult recorded snapshot={recorded} log={[]} permalink={recordedUrl} /> : null}
      </div>
    </FormProvider>
  );
};

export default Repair;
