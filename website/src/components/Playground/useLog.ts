import React from "react";

import type { PlaygroundParams } from "./params";

/** The log of a run. */
export type Log = {
  log: string[];
  clearLog: () => void;
  /** Returns the function that adds a message to the log and the console, or `undefined` if the logger is off. */
  loggerOf: (
    params: PlaygroundParams,
  ) => ((message: string) => void) | undefined;
};

/** Collects the log of a run to show it with the result. */
export const useLog = (): Log => {
  const [log, setLog] = React.useState<string[]>([]);
  return {
    log,
    clearLog: () => setLog([]),
    loggerOf: ({ logger }) =>
      logger === "on"
        ? (message) => {
            console.log(message);
            setLog((log) => log.concat(message));
          }
        : undefined,
  };
};
