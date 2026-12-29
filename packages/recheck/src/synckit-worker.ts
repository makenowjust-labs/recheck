import { runAsWorker } from "synckit";

/* @ts-expect-error */
import { check, repair } from "../lib/main.js";
import type { RepairParameters } from "..";
import type { SynckitResult } from "./main";

runAsWorker(
  async (
    method: "check" | "repair",
    source: string,
    flags: string,
    params: RepairParameters,
    needsLogs: boolean,
  ): Promise<SynckitResult> => {
    const logs: string[] = [];
    const logger = needsLogs
      ? (message: string) => void logs.push(message)
      : undefined;
    const run = method === "repair" ? repair : check;
    const result = await run(source, flags, { ...params, logger });
    return { result, logs };
  },
);
