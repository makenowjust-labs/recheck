import useBaseUrl from '@docusaurus/useBaseUrl';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import React from 'react';
import { FormProvider } from 'react-hook-form';

import { availableBuilds, formatBuild, isAtLeast } from './builds';
import DemoAlerts from './DemoAlerts';
import DemoInput from './DemoInput';
import DemoResult from './DemoResult';
import { isolate } from './isolation';
import { encode, makeSnapshot, summarize } from './permalink';
import { runtimeCommandsOf } from './runtimes';
import { useLog } from './useLog';
import { useRun } from './useRun';

import type { Build } from './builds';
import type { PlaygroundParams } from './params';
import type { Snapshot } from './permalink';

// The first release whose browser build runs the runtime attacks, which is the one after 5.0.0-beta.2.
const BROWSER_RUNTIME_ATTACK_VERSION = '5.0.0-beta.3';

/** Returns why the runtime attacks cannot run in this browser, or `null` if they can. */
const unavailabilityOf = (
  build: Build,
  { dialect = 'javascript' }: PlaygroundParams,
  runtimeAttackCommand: Record<string, string>,
): string | null => {
  const name = typeof dialect === 'string' ? dialect : dialect.name;
  if (!isAtLeast(build, BROWSER_RUNTIME_ATTACK_VERSION)) {
    return `recheck ${formatBuild(build)} does not run the runtime-attack verification in the browser.`;
  }
  if (!window.crossOriginIsolated) {
    return 'The runtime-attack verification does not run, since this browser does not isolate this page.';
  }
  if (name !== 'javascript' && !(name in runtimeAttackCommand)) {
    return `The Playground does not run the runtime-attack verification of the ${name} dialect.`;
  }
  return null;
};

const repairUrlOf = ({ build, input, params }: Snapshot): string =>
  `/playground/repair/#${encode({ v: 1, build, input, params }, 'input')}`;

const Demo: React.FC = () => {
  const { siteConfig } = useDocusaurusContext();
  const builds = React.useMemo(() => availableBuilds(siteConfig.customFields ?? {}), [siteConfig.customFields]);
  const { log, clearLog, loggerOf } = useLog();
  const [notice, setNotice] = React.useState<string | null>(null);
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
        const runtimeAttackCommand = runtimeCommandsOf(
          siteConfig.customFields ?? {},
          siteConfig.baseUrl,
          window.location.origin,
        );
        const unavailable = params.runtimeAttack ? unavailabilityOf(build, params, runtimeAttackCommand) : null;
        setNotice(unavailable);
        return checker.check(source, flags, {
          ...params,
          // The check would end with an error at the first attack.
          ...(unavailable !== null ? { runtimeAttack: false } : {}),
          ...(params.runtimeAttack && unavailable === null ? { runtimeAttackCommand } : {}),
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
        />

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
