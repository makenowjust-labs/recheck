import useBaseUrl from '@docusaurus/useBaseUrl';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import React from 'react';
import { FormProvider } from 'react-hook-form';

import { availableBuilds } from './builds';
import DemoAlerts from './DemoAlerts';
import DemoInput from './DemoInput';
import DemoResult from './DemoResult';
import { isolate } from './isolation';
import { encode, makeSnapshot, summarize } from './permalink';
import RuntimeAttack, { unavailabilityOf } from './RuntimeAttack';
import { runtimeCommandsOf } from './runtimes';
import Timeout from './Timeout';
import { useLog } from './useLog';
import { useRun } from './useRun';

import type { Snapshot } from './permalink';

const repairUrlOf = ({ build, input, params }: Snapshot): string =>
  `/playground/repair/#${encode({ v: 1, build, input, params }, 'input')}`;

const Demo: React.FC = () => {
  const { siteConfig } = useDocusaurusContext();
  const builds = React.useMemo(() => availableBuilds(siteConfig.customFields ?? {}), [siteConfig.customFields]);
  const { log, clearLog, loggerOf } = useLog();
  const [notice, setNotice] = React.useState<string | null>(null);
  // The browser runs the attacks of JavaScript, and the site has the runtimes of the others.
  const attackedDialects = ['javascript', ...Object.keys(siteConfig.customFields?.['runtimes'] ?? {})];
  const isolationWorkerUrl = useBaseUrl('/isolation-worker.js');
  const playgroundUrl = useBaseUrl('/playground/');

  React.useEffect(() => {
    void isolate(isolationWorkerUrl, playgroundUrl);
  }, []);

  const { methods, build, defaultBuild, running, current, currentUrl, recorded, recordedUrl, error, run, cancel } =
    useRun({
      mode: 'check',
      builds,
      onStart: () => {
        clearLog();
        setNotice(null);
      },
      run: (checker, { source, flags }, { build, params }, signal) => {
        const { dialect = 'javascript' } = params;
        const name = typeof dialect === 'string' ? dialect : dialect.name;
        const isAvailable = params.runtimeAttack === true && unavailabilityOf(build, name, attackedDialects) === null;
        if (isAvailable && !window.crossOriginIsolated) {
          setNotice('The runtime-attack verification does not run, since this browser does not isolate this page.');
        }
        return checker.check(source, flags, {
          ...params,
          // The check would end with an error at the first attack that it cannot run.
          ...(isAvailable && window.crossOriginIsolated
            ? {
                runtimeAttackCommand: runtimeCommandsOf(
                  siteConfig.customFields ?? {},
                  siteConfig.baseUrl,
                  window.location.origin,
                ),
              }
            : { runtimeAttack: false }),
          logger: loggerOf(params),
          signal,
        });
      },
      makeSnapshot: ({ build, input, params }, record) => makeSnapshot({ build, input, params, ...record }),
    });

  return (
    <FormProvider {...methods}>
      <div className="container">
        <DemoAlerts
          build={build}
          recordedBuild={recorded?.build ?? null}
          error={error}
          notice={notice}
          action="Check"
        />

        <DemoInput
          mode="check"
          action="Check"
          running={running}
          run={run}
          cancel={cancel}
          builds={builds}
          build={build}
          defaultBuild={defaultBuild}
        >
          <Timeout build={build} mode="check" running={running} />
          <RuntimeAttack build={build} dialects={attackedDialects} running={running} />
        </DemoInput>

        {running || current !== null ? (
          <DemoResult
            result={current?.result ?? null}
            time={current?.time ?? 0}
            log={log}
            build={current?.build ?? build}
            date={current?.date ?? null}
            permalink={current === null ? null : currentUrl}
            repairUrl={current === null ? null : repairUrlOf(current)}
          >
            {recorded !== null && current !== null ? (
              summarize(recorded.result) === summarize(current.result) ? (
                <div className="alert alert--success margin-bottom--md">The result matches the recorded one.</div>
              ) : (
                <div className="alert alert--warning margin-bottom--md">
                  The result differs from the recorded one: {summarize(recorded.result)}
                </div>
              )
            ) : null}
          </DemoResult>
        ) : null}

        {recorded !== null ? (
          <DemoResult
            recorded
            result={recorded.result}
            time={recorded.time}
            log={[]}
            build={recorded.build}
            date={recorded.date}
            permalink={recordedUrl}
            repairUrl={repairUrlOf(recorded)}
          />
        ) : null}
      </div>
    </FormProvider>
  );
};

export default Demo;
