import { createSyncFn } from "synckit";

import { check as checkAgent, repair as repairAgent } from "./lib/agent";
import * as env from "./lib/env";
import { nodeRequire } from "./require";
import * as java from "./lib/java";
import * as native from "./lib/native";
import * as pure from "./lib/pure";
import { WorkerPool } from "./lib/worker-pool";

import type {
  Diagnostics,
  HasAbortSignal,
  Parameters,
  RepairParameters,
  Rx,
} from "..";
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

/** `repair` implementation. */
export async function repair(
  source: string,
  flags: string,
  params: RepairParameters & HasAbortSignal = {},
): Promise<Rx> {
  validateArguments(source, flags);
  const b = await selectBackend();
  switch (b.type) {
    case "agent":
      return repairAgent(b.agent, source, flags, params);
    case "pool":
      return b.pool.repair(source, flags, params);
    case "pure":
      return pure.repair(source, flags, params);
  }
}

type SyncFn = (
  method: "check" | "repair",
  source: string,
  flags: string,
  params: RepairParameters,
) => Diagnostics | Rx;

/** Runs the method of the pure implementation. */
const pureSyncFn: SyncFn = (method, source, flags, params) =>
  method === "repair"
    ? pure.repair(source, flags, params)
    : pure.check(source, flags, params);

/** The result of the synckit worker. */
export type SynckitResult = {
  result: Diagnostics | Rx;
  logs: string[];
};

type SynckitFn = (
  method: "check" | "repair",
  source: string,
  flags: string,
  params: RepairParameters,
  needsLogs: boolean,
) => SynckitResult;

/** The function calling the synckit worker, which is created on the first use. */
let synckitFn: SynckitFn | null = null;

/** Runs the method on the synckit worker, and calls the logger after it. */
const synckitSyncFn: SyncFn = (method, source, flags, params) => {
  if (synckitFn === null) {
    synckitFn = createSyncFn<SynckitFn>(
      nodeRequire.resolve("./synckit-worker"),
    );
  }

  // A function cannot be sent to the worker.
  const { logger, ...newParams } = params;
  const needsLogs = Boolean(logger);
  const { result, logs } = synckitFn(
    method,
    source,
    flags,
    newParams,
    needsLogs,
  );
  for (const message of logs) {
    logger?.(message);
  }

  return result;
};

/** Returns the function of `RECHECK_SYNC_BACKEND`. */
const selectSyncFn = (): SyncFn => {
  const name = env.RECHECK_SYNC_BACKEND();
  switch (name) {
    case "synckit":
      return synckitSyncFn;
    case "pure":
      return pureSyncFn;
  }
  throw new Error(`invalid sync backend: ${name}`);
};

export const checkSync = (
  source: string,
  flags: string,
  params: Parameters = {},
): Diagnostics => {
  validateArguments(source, flags);
  return selectSyncFn()("check", source, flags, params) as Diagnostics;
};

export const repairSync = (
  source: string,
  flags: string,
  params: RepairParameters = {},
): Rx => {
  validateArguments(source, flags);
  return selectSyncFn()("repair", source, flags, params) as Rx;
};
