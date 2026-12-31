import Link from '@docusaurus/Link';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import React from 'react';
import { FormProvider } from 'react-hook-form';

import Select from '../form/Select';
import TextInput from '../form/TextInput';
import { availableBuilds, isAtLeast } from './builds';
import styles from './Demo.module.css';
import DemoAlerts from './DemoAlerts';
import DemoInput from './DemoInput';
import Field from './Field';
import { CAPTURES, KEEP_LABELS, keepOf, keepValues, sameKeep } from './keep';
import { differencesOfRepairs, makeRepairSnapshot } from './permalink';
import RepairResult from './RepairResult';
import Timeout from './Timeout';
import { useLog } from './useLog';
import { useRun } from './useRun';

// The first release that has `repair`, which is the one after 5.0.0-beta.4.
const REPAIR_VERSION = '5.0.0-beta.5';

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
      ownValues: (snapshot) => keepValues(snapshot?.keep ?? 'all'),
      sameOwnRequest: (snapshot, values) => sameKeep(snapshot.keep, keepOf(values)),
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
          <Timeout build={build} mode="repair" running={running} />
          <div className={styles.fieldRow}>
            <Field id="keep" title="Keep" details={{ to: '/docs/usage/repair', name: 'Repair' }}>
              <Select
                id="keep"
                name="keep"
                values={Object.keys(KEEP_LABELS)}
                labels={KEEP_LABELS}
                defaultValue="all"
                disabled={running}
              />
            </Field>
            {methods.watch('keep') === CAPTURES ? (
              <Field id="keepCaptures" title="Captures (numbers or names)">
                <TextInput
                  id="keepCaptures"
                  name="keepCaptures"
                  defaultValue={keepValues('all').keepCaptures}
                  placeholder="1, year"
                  disabled={running}
                />
              </Field>
            ) : null}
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
