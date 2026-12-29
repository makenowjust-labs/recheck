import * as pure from "./pure";

import type { Runner } from "./runner";

declare global {
  /** A port to communicate to the parent process. */
  var port: {
    onMessage(callback: (message: string) => void): void;
    postMessage(message: string): void;
  };

  /** The runner of the runtime attacks, or `null` where they do not run. */
  var runner: Runner | null;
}

// Sets a handler to check.
port.onMessage(async (message) => {
  const request = JSON.parse(message);
  let logger: ((message: string) => void) | undefined = undefined;
  if (request.params.logger !== undefined) {
    logger = (message: string) => {
      port.postMessage(JSON.stringify({ id: request.id, message }));
    };
  }
  const { source, flags } = request;
  const params = { ...request.params, logger };
  try {
    if (request.method === "repair") {
      const result = pure.repair(source, flags, params);
      port.postMessage(JSON.stringify({ id: request.id, result }));
      return;
    }
    if (runner !== null && params.runtimeAttack) {
      await runner.start();
    }
    const result = pure.check(source, flags, params, runner ?? undefined);
    port.postMessage(JSON.stringify({ id: request.id, result }));
  } catch (err) {
    const message = err instanceof Error ? err.message : String(err);
    port.postMessage(JSON.stringify({ id: request.id, error: { message } }));
  }
});

// The beloe two lines are dummy to pass a type checking.
declare function createWorker(): Worker;
export { createWorker as default };
