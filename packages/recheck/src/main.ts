import { createSyncFn } from "synckit";

import { check as checkAgent } from "./lib/agent";
import * as env from "./lib/env";
import { nodeRequire } from "./require";
import * as java from "./lib/java";
import * as native from "./lib/native";
import * as pure from "./lib/pure";
import { WorkerPool } from "./lib/worker-pool";

import type { Diagnostics, HasAbortSignal, Parameters } from "..";
import type { Agent } from "./lib/agent";

/** A collection of variables to mock. */
type Mock = {
  agent: Agent | null | undefined;
  pool: WorkerPool | null;
};

/** Exposes this to mock `agent` and `pool`. */
export const __mock__: Mock = {
  agent: undefined,
  pool: null,
};

type Backend =
  | { type: "agent"; agent: Agent }
  | { type: "pool"; pool: WorkerPool }
  | { type: "pure" };

const validateArguments = (source: unknown, flags: unknown): void => {
  /* c8 ignore start */
  if (typeof source !== "string") {
    throw new TypeError(
      `Expected 'source' to be a string, but got ${typeof source}`,
    );
  }
  if (typeof flags !== "string") {
    throw new TypeError(
      `Expected 'flags' to be a string, but got ${typeof flags}`,
    );
  }
  /* c8 ignore stop */
};

const ensurePoolBackend = (): Backend => {
  if (__mock__.pool === null) {
    __mock__.pool = new WorkerPool(1);
  }
  return { type: "pool", pool: __mock__.pool };
};

/** Starts the agent of the backend, or returns `null` if it is not available. */
async function startAgent(
  name: "auto" | "java" | "native",
): Promise<Agent | null> {
  switch (name) {
    case "java":
      return java.ensure();
    case "native":
      return native.ensure();
    case "auto":
      for (const { ensure } of [native, java]) {
        try {
          const agent = await ensure();
          if (agent) return agent;
        } catch {
          // The next one may start.
        }
      }
      return null;
  }
}

/** The agent being started, which the calls until it starts share. */
let startingAgent: Promise<Agent | null> | null = null;

/** Returns the running agent, which is started on the first call and on the next call after it ends. */
async function ensureAgent(
  name: "auto" | "java" | "native",
): Promise<Agent | null> {
  if (__mock__.agent !== undefined && !__mock__.agent?.isClosed) {
    return __mock__.agent;
  }

  startingAgent ??= startAgent(name).finally(() => {
    startingAgent = null;
  });
  const agent = await startingAgent;
  __mock__.agent = agent;
  return agent;
}

/** Returns the backend of `RECHECK_BACKEND`. */
async function selectBackend(): Promise<Backend> {
  const name = env.RECHECK_BACKEND();
  switch (name) {
    case "auto":
    case "java":
    case "native":
      break;
    case "worker":
      return ensurePoolBackend();
    case "pure":
      return { type: "pure" };
    default:
      throw new Error(`invalid backend: ${name}`);
  }

  const agent = await ensureAgent(name);
  if (agent === null) {
    if (name !== "auto") {
      throw new Error("there is no available implementation");
    }
    return ensurePoolBackend();
  }

  return { type: "agent", agent };
}

/** `check` implementation. */
export async function check(
  source: string,
  flags: string,
  params: Parameters & HasAbortSignal = {},
): Promise<Diagnostics> {
  validateArguments(source, flags);
  const b = await selectBackend();
  switch (b.type) {
    case "agent":
      return checkAgent(b.agent, source, flags, params);
    case "pool":
      return b.pool.check(source, flags, params);
    case "pure":
      return pure.check(source, flags, params);
  }
}

type SyncFn = (
  source: string,
  flags: string,
  params: Parameters,
) => Diagnostics;

/** The result of the synckit worker. */
export type SynckitResult = {
  diagnostics: Diagnostics;
  logs: string[];
};

type SynckitFn = (
  source: string,
  flags: string,
  params: Parameters,
  needsLogs: boolean,
) => SynckitResult;

/** The function calling the synckit worker, which is created on the first use. */
let synckitFn: SynckitFn | null = null;

/** Checks on the synckit worker, and calls the logger after the check. */
const checkOnSynckit: SyncFn = (source, flags, params) => {
  if (synckitFn === null) {
    synckitFn = createSyncFn<SynckitFn>(
      nodeRequire.resolve("./synckit-worker"),
    );
  }

  // A function cannot be sent to the worker.
  const { logger, ...newParams } = params;
  const needsLogs = Boolean(logger);
  const { diagnostics, logs } = synckitFn(source, flags, newParams, needsLogs);
  for (const message of logs) {
    logger?.(message);
  }

  return diagnostics;
};

/** Returns the function of `RECHECK_SYNC_BACKEND`. */
const selectSyncFn = (): SyncFn => {
  const name = env.RECHECK_SYNC_BACKEND();
  switch (name) {
    case "synckit":
      return checkOnSynckit;
    case "pure":
      return pure.check;
  }
  throw new Error(`invalid sync backend: ${name}`);
};

export const checkSync = (
  source: string,
  flags: string,
  params: Parameters = {},
): Diagnostics => {
  validateArguments(source, flags);
  return selectSyncFn()(source, flags, params);
};
