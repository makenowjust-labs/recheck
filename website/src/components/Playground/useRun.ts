import React from "react";
import { useForm } from "react-hook-form";

import { findBuild, formatBuild } from "./builds";
import { loadChecker, messageOf } from "./checker";
import { extract, formValues, parseParams } from "./params";
import { decode, encode, sameRequest } from "./permalink";

import type { Diagnostics, Rx } from "recheck";
import type { UseFormReturn } from "react-hook-form";
import type { Build } from "./builds";
import type { Checker } from "./checker";
import type { Mode, PlaygroundParams } from "./params";
import type { InvalidInput, Snapshots } from "./permalink";

type FormRecord = Record<string, unknown>;

type ResultByMode = { check: Diagnostics; repair: Rx };

/** The input and the parameters of a run, with the form values that they come from. */
export type RunRequest = {
  build: Build;
  input: string;
  params: PlaygroundParams;
  values: FormRecord;
};

/** What a page runs on its inputs. */
export type Runner<M extends Mode> = {
  mode: M;
  builds: Build[];
  /** Returns the form values that only this page has, or their defaults without a snapshot. */
  ownValues?: (snapshot: Snapshots[M] | null) => Record<string, string>;
  /** Whether the values that only this page has request the same as the snapshot. */
  sameOwnRequest?: (snapshot: Snapshots[M], values: FormRecord) => boolean;
  /** Runs before the build is loaded. */
  onStart?: () => void;
  run: (
    checker: Checker,
    regexp: { source: string; flags: string },
    request: RunRequest,
    signal: AbortSignal,
  ) => Promise<ResultByMode[M]>;
  makeSnapshot: (
    request: RunRequest,
    record: {
      result: ResultByMode[M] | InvalidInput;
      time: number;
      date: string;
    },
  ) => Snapshots[M];
};

/** The state of a page, whose results are recorded in its URL. */
export type Run<M extends Mode> = {
  methods: UseFormReturn;
  build: Build;
  defaultBuild: Build;
  running: boolean;
  /** The result of the last run, and its permalink. */
  current: Snapshots[M] | null;
  currentUrl: string | null;
  /** The result that the page was opened with, and its permalink. */
  recorded: Snapshots[M] | null;
  recordedUrl: string | null;
  error: string | null;
  run: () => void;
  cancel: () => void;
};

/** Runs recheck on the form of a page until the user cancels it or leaves the page. */
export const useRun = <M extends Mode>(runner: Runner<M>): Run<M> => {
  const {
    mode,
    builds,
    ownValues = () => ({}),
    sameOwnRequest = () => true,
  } = runner;
  const defaultBuild = builds[0]!;

  const methods = useForm();
  const controllerRef = React.useRef<AbortController | null>(null);
  const leftRef = React.useRef(false);
  const [running, setRunning] = React.useState(false);
  const [current, setCurrent] = React.useState<Snapshots[M] | null>(null);
  const [currentUrl, setCurrentUrl] = React.useState<string | null>(null);
  const [recorded, setRecorded] = React.useState<Snapshots[M] | null>(null);
  const [recordedUrl, setRecordedUrl] = React.useState<string | null>(null);
  const [error, setError] = React.useState<string | null>(null);

  const buildOf = (version: unknown): Build =>
    findBuild(builds, String(version)) ?? defaultBuild;

  React.useEffect(() => {
    leftRef.current = false;
    return () => {
      leftRef.current = true;
      controllerRef.current?.abort();
    };
  }, []);

  React.useEffect(() => {
    const snapshot = decode(window.location.hash, mode);
    const request = snapshot ?? decode(window.location.hash, "input");
    if (request === null) return;
    setRecorded(snapshot);
    setRecordedUrl(window.location.href);
    const { build = defaultBuild, input, params = {} } = request;
    methods.reset({
      input,
      ...formValues(params),
      version: formatBuild(buildOf(formatBuild(build))),
      ...ownValues(snapshot),
    });
  }, []);

  const isRecorded = (
    snapshot: Snapshots[M],
    { build, input, params, values }: RunRequest,
  ): boolean =>
    sameRequest(snapshot, input, params, build, mode) &&
    sameOwnRequest(snapshot, values);

  const execute = async (values: FormRecord): Promise<void> => {
    const input = String(values["input"]);
    const build = buildOf(values["version"]);
    const params = parseParams(values, build, mode);
    const request = { build, input, params, values };

    if (recorded !== null && !isRecorded(recorded, request)) setRecorded(null);

    controllerRef.current = new AbortController();
    const { signal } = controllerRef.current;
    let checker;
    try {
      checker = await loadChecker(build, signal);
    } catch (error) {
      setError(
        `Failed to load recheck ${formatBuild(build)}: ${messageOf(error)}`,
      );
      return;
    }
    if (checker === null) return;

    const regexp = extract(input);
    const startTime = Date.now();
    let result: ResultByMode[M] | InvalidInput = { status: "invalid" };
    if (regexp !== null) {
      try {
        result = await runner.run(checker, regexp, request, signal);
      } catch (error) {
        setError(
          `Failed to ${mode} with recheck ${formatBuild(build)}: ${messageOf(error)}`,
        );
        return;
      }
      // The URL is no longer of this page.
      if (leftRef.current) return;
    }

    const snapshot = runner.makeSnapshot(request, {
      result,
      time: Date.now() - startTime,
      date: new Date().toISOString(),
    });
    window.history.replaceState(null, "", `#${encode(snapshot, mode)}`);
    setCurrent(snapshot);
    setCurrentUrl(window.location.href);
  };

  const run = methods.handleSubmit(async (values) => {
    setRunning(true);
    setCurrent(null);
    setError(null);
    runner.onStart?.();
    await execute(values);
    setRunning(false);
  });

  return {
    methods,
    build: buildOf(methods.watch("version")),
    defaultBuild,
    running,
    current,
    currentUrl,
    recorded,
    recordedUrl,
    error,
    run,
    cancel: () => controllerRef.current?.abort(),
  };
};
