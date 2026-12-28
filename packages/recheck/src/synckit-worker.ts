import { runAsWorker } from "synckit";

/* @ts-expect-error */
import { check } from "../lib/main.js";
import type { Parameters } from "..";
import type { SynckitResult } from "./main";

runAsWorker(
  async (
    source: string,
    flags: string,
    params: Parameters,
    needsLogs: boolean,
  ): Promise<SynckitResult> => {
    const logs: string[] = [];
    const logger = needsLogs
      ? (message: string) => void logs.push(message)
      : undefined;
    const diagnostics = await check(source, flags, { ...params, logger });
    return { diagnostics, logs };
  },
);
