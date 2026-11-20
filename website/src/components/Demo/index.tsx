import useBaseUrl from '@docusaurus/useBaseUrl';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import React from 'react';
import { FormProvider, useForm } from 'react-hook-form';

import { availableBuilds, findBuild, formatBuild, isAtLeast, sameBuild } from './builds';
import { loadChecker } from './checker';
import DemoInput from './DemoInput';
import DemoResult from './DemoResult';
import { isolate } from './isolation';
import { extract, formValues, parseParams } from './params';
import { decode, encode, makeSnapshot, sameRequest, summarize } from './permalink';
import { runtimeCommandsOf } from './runtimes';

import type { Diagnostics } from 'recheck';
import type { InvalidInput, Snapshot } from './permalink';

const messageOf = (error: unknown): string => (error instanceof Error ? error.message : String(error));

// The first release whose browser build runs the runtime attacks, which is the one after 5.0.0-beta.2.
const BROWSER_RUNTIME_ATTACK_VERSION = '5.0.0-beta.3';

const Demo: React.FC = () => {
  const { siteConfig } = useDocusaurusContext();
  const builds = React.useMemo(() => availableBuilds(siteConfig.customFields ?? {}), [siteConfig.customFields]);
  const defaultBuild = builds[0]!;

  const methods = useForm();
  const [running, setRunning] = React.useState(false);
  const [current, setCurrent] = React.useState<Snapshot | null>(null);
  const [log, setLog] = React.useState<string[]>([]);
  const [recorded, setRecorded] = React.useState<Snapshot | null>(null);
  const [error, setError] = React.useState<string | null>(null);
  const [notice, setNotice] = React.useState<string | null>(null);
  const isolationWorkerUrl = useBaseUrl('/isolation-worker.js');
  const playgroundUrl = useBaseUrl('/playground/');

  React.useEffect(() => {
    void isolate(isolationWorkerUrl, playgroundUrl);
  }, []);
  const abortControllerRef = React.useRef<AbortController | null>(null);

  const build = findBuild(builds, String(methods.watch('version'))) ?? defaultBuild;

  React.useEffect(() => {
    const snapshot = decode(window.location.hash);
    if (snapshot !== null) {
      setRecorded(snapshot);
      const recordedBuild = findBuild(builds, formatBuild(snapshot.build)) ?? defaultBuild;
      methods.reset({ input: snapshot.input, ...formValues(snapshot.params), version: formatBuild(recordedBuild) });
    }
  }, []);

  const check = methods.handleSubmit(async (values) => {
    setRunning(true);
    setCurrent(null);
    setLog([]);
    setError(null);
    setNotice(null);

    const input = String(values['input']);
    const build = findBuild(builds, String(values['version'])) ?? defaultBuild;
    const params = parseParams(values, build);
    const extracted = extract(input);

    if (recorded !== null && !sameRequest(recorded, input, params, build)) {
      setRecorded(null);
    }

    let checker;
    try {
      checker = await loadChecker(build);
    } catch (error) {
      setError(`Failed to load recheck ${formatBuild(build)}: ${messageOf(error)}`);
      setRunning(false);
      return;
    }

    const start = Date.now();
    let result: Diagnostics | InvalidInput;
    if (extracted === null) {
      result = { status: 'invalid' };
    } else {
      const { logger, ...checkParams } = params;
      const runsRuntimeAttack = isAtLeast(build, BROWSER_RUNTIME_ATTACK_VERSION);
      if (checkParams.runtimeAttack) {
        if (!runsRuntimeAttack) {
          setNotice(`recheck ${formatBuild(build)} does not run the runtime-attack verification in the browser.`);
        } else if (!window.crossOriginIsolated) {
          setNotice('The runtime-attack verification does not run, since this browser does not isolate this page.');
        }
      }
      const controller = new AbortController();
      abortControllerRef.current = controller;
      try {
        result = await checker.check(extracted.source, extracted.flags, {
          ...checkParams,
          ...(runsRuntimeAttack
            ? {
                runtimeAttackCommand: runtimeCommandsOf(
                  siteConfig.customFields ?? {},
                  siteConfig.baseUrl,
                  window.location.origin,
                ),
              }
            : {}),
          logger:
            logger === 'on'
              ? (message: string) => {
                  console.log(message);
                  setLog((log) => log.concat(message));
                }
              : undefined,
          signal: controller.signal,
        });
      } catch (error) {
        setError(`Failed to check with recheck ${formatBuild(build)}: ${messageOf(error)}`);
        setRunning(false);
        return;
      } finally {
        abortControllerRef.current = null;
      }
    }

    const snapshot = makeSnapshot({
      build,
      input,
      params,
      result,
      time: Date.now() - start,
      date: new Date().toISOString(),
    });
    window.history.replaceState(null, '', `#${encode(snapshot)}`);
    setCurrent(snapshot);
    setRunning(false);
  });

  const cancel = React.useCallback(() => {
    abortControllerRef.current?.abort();
  }, []);

  const permalink = typeof window === 'undefined' ? null : window.location.href;

  return (
    <FormProvider {...methods}>
      <div className="container">
        {build.type === 'head' ? (
          <div className="alert alert--info margin-vert--lg" role="note">
            HEAD is recheck built from commit {build.commit.slice(0, 7)} of the main branch. Its results may change
            between builds, so a permalink records the build that produced them.
          </div>
        ) : null}

        {error !== null ? (
          <div className="alert alert--danger margin-vert--lg" role="alert">
            {error}
          </div>
        ) : null}

        {notice !== null ? (
          <div className="alert alert--warning margin-vert--lg" role="alert">
            {notice}
          </div>
        ) : null}

        {recorded !== null && !sameBuild(recorded.build, build) ? (
          <div className="alert alert--warning margin-vert--lg" role="alert">
            This permalink was recorded with recheck {formatBuild(recorded.build)}, but the Playground now runs{' '}
            {formatBuild(build)}. Press Check to run the same input and parameters again and compare the results.
          </div>
        ) : null}

        <DemoInput
          running={running}
          check={check}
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
            permalink={current === null ? null : permalink}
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
            permalink={permalink}
          />
        ) : null}
      </div>
    </FormProvider>
  );
};

export default Demo;
