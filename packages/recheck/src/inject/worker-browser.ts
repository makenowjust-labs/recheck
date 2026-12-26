import { Runner } from "../lib/runner";
import createRuntimeWorker from "../lib/runtime-worker";

/** A port to communicate to the parent process. */
export const port = {
  onMessage(callback: (message: string) => void): void {
    self.addEventListener("message", ({ data }) => callback(data));
  },
  postMessage(message: string): void {
    self.postMessage(message);
  },
};

/** The runner of the runtime attacks, which needs the shared memory of a cross-origin isolated page. */
export const runner: Runner | null =
  typeof SharedArrayBuffer === "undefined"
    ? null
    : new Runner(createRuntimeWorker);
