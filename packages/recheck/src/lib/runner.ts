import { RuntimeBuffer } from "./runtime-buffer";

/** RunResult is the result of a run, whose exit code is `null` on a timeout. */
export type RunResult = {
  code: number | null;
  out: string;
  err: string;
};

/** The time to wait for a stopped command to end before its worker is terminated, in milliseconds. */
const STOP_TIMEOUT = 200;

/**
 * Runner runs the commands of the runtime attacks on a runtime worker, blocking the thread until a run ends.
 *
 * It is the runner that the Scala.js build takes.
 * `browser` runs on the engine of the browser, and another command is the WASI command at the URL of its replacement.
 */
export class Runner {
  private readonly createWorker: () => Worker;
  private buffer: RuntimeBuffer = new RuntimeBuffer();
  private worker: Worker | null = null;

  constructor(createWorker: () => Worker) {
    this.createWorker = createWorker;
  }

  /**
   * Starts the runtime worker unless it is running.
   *
   * A worker does not start while the thread creating it is blocked, so it starts before the checking.
   * Without a worker (e.g. one that the page forbids), no command is available.
   */
  start(): Promise<void> {
    if (this.worker !== null) return Promise.resolve();
    return new Promise((resolve) => {
      let worker: Worker;
      try {
        worker = this.createWorker();
      } catch {
        resolve();
        return;
      }
      worker.addEventListener("error", () => resolve(), { once: true });
      worker.addEventListener(
        "message",
        () => {
          this.worker = worker;
          resolve();
        },
        { once: true },
      );
      // A terminated worker can still write to its buffer (see `runWASI` of `Runtime`).
      this.buffer = new RuntimeBuffer();
      worker.postMessage({ type: "start", memory: this.buffer.memory });
    });
  }

  /** Returns whether the command runs here, which is `browser` or a command with the URL of its WASI command. */
  isAvailable(command: string, replacement?: string): boolean {
    return (
      this.worker !== null &&
      (command === "browser" || replacement !== undefined)
    );
  }

  /**
   * Loads the WASI command at the URL of the replacement, so that its first run starts without the loading.
   *
   * It returns the error of a failed loading, or `null`, and terminates the worker on a timeout.
   */
  load(command: string, replacement?: string, timeout?: number): string | null {
    if (
      this.worker === null ||
      command === "browser" ||
      replacement === undefined
    ) {
      return null;
    }
    this.buffer.reset();
    this.worker.postMessage({ type: "load", url: replacement });
    if (this.buffer.waitDone(timeout)) {
      return this.buffer.code === 0 ? null : this.buffer.error;
    }
    this.worker.terminate();
    this.worker = null;
    return `cannot load ${replacement}: timed out`;
  }

  /**
   * Runs the command with the arguments on the input, and returns after it exits or a timeout passes.
   *
   * `limit` limits the time of the whole run, and `timeout` the time after the command prints the marker as a line.
   * On a timeout the command is stopped, with its worker if it does not stop.
   */
  run(
    command: string,
    args: string[],
    replacement: string | undefined,
    input: string,
    marker: string,
    limit: number = Infinity,
    timeout: number = Infinity,
  ): RunResult {
    if (this.worker === null) {
      return { code: 1, out: "", err: "The runtime worker is not running." };
    }
    const end = performance.now() + limit;
    this.buffer.reset();
    this.worker.postMessage({
      type: "run",
      command,
      args,
      url: replacement,
      input,
      marker,
    });
    if (
      this.buffer.waitStart(limit) &&
      this.buffer.waitDone(Math.min(timeout, end - performance.now()))
    ) {
      return {
        code: this.buffer.code,
        out: this.buffer.output,
        err: this.buffer.error,
      };
    }
    this.buffer.stop();
    // A matching of the engine of the browser cannot read the stop flag.
    if (command === "browser" || !this.buffer.waitDone(STOP_TIMEOUT)) {
      this.worker.terminate();
      this.worker = null;
    }
    return { code: null, out: this.buffer.output, err: "" };
  }
}
