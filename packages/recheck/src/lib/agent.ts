import { spawn } from "child_process";

import { cancelledResult } from "./cancelled";
import { decodeDiagnostics, decodeRx, decodeString } from "./codec";

import type { ChildProcess, StdioNull, StdioPipe } from "child_process";

import type {
  Diagnostics,
  HasAbortSignal,
  Parameters,
  RepairParameters,
  Rx,
} from "../..";

/** Ref is a pair of promise `resolve`/`reject` functions, and `subscribe` handler of request. */
type Ref = {
  resolve: (value: any) => void;
  reject: (err: Error) => void;
  subscribe: ((message: any) => void) | null;
};

/**
 * Agent is a shallow `recheck agent` command wrapper.
 * It is JSON-RPC client via `child` process's stdio.
 */
export class Agent {
  /** A child process of `recheck agent`. */
  private readonly child: ChildProcess;

  /** The next request ID number. */
  private nextID: number;

  /** A mapping from request ID to corresponding promise reference. */
  private readonly refs: Map<number, Ref>;

  /** The error that every request is rejected with after the end of the process, or `null` while it runs. */
  private closeError: Error | null;

  constructor(child: ChildProcess) {
    this.child = child;
    this.nextID = 0;
    this.refs = new Map();
    this.closeError = null;
    this.handleClose();
    this.handle();
  }

  /** Whether the process has ended, so that this answers no more requests. */
  public get isClosed(): boolean {
    return this.closeError !== null;
  }

  /** Sends a request to `recheck agent` process. */
  public request(
    method: string,
    params: any,
    subscribe: ((message: any) => void) | null = null,
  ): { id: number; promise: Promise<any> } {
    const id = this.nextID++;
    const promise = new Promise((resolve, reject) => {
      if (this.closeError !== null) {
        reject(this.closeError);
        return;
      }

      const object = {
        jsonrpc: "2.0",
        id,
        method,
        params,
      };
      const text = JSON.stringify(object) + "\n";
      this.child.stdin!.write(text);
      this.registerRef(id, { resolve, reject, subscribe });
    });
    return { id, promise };
  }

  /** Sends a notification to `recheck agent` process. */
  public notify(method: string, params: any): Promise<void> {
    return new Promise((resolve) => {
      const object = {
        jsonrpc: "2.0",
        method,
        params,
      };
      const text = JSON.stringify(object) + "\n";
      if (!this.isClosed) {
        this.child.stdin!.write(text);
      }
      resolve();
    });
  }

  /** Sets up handlers to the end of `recheck agent` process. */
  private handleClose(): void {
    this.child.on("error", (error) => this.close(error));
    this.child.on("exit", () => {
      // Node must not end before the `close` event, which comes after the rest of the output.
      if (this.refs.size > 0) {
        (this.child.stdout as any).ref?.();
      }
    });
    this.child.on("close", (code, signal) => {
      const reason = signal === null ? `exit code: ${code}` : signal;
      this.close(new Error(`recheck agent is closed (${reason})`));
    });
    // A write to an ended process fails before the `close` event.
    this.child.stdin!.on("error", (error) => this.close(error));
  }

  /** Ends the process, and rejects the requests with the error. */
  private close(error: Error): void {
    if (this.isClosed) {
      return;
    }

    this.closeError = error;
    this.child.unref();
    this.child.kill();
    for (const ref of this.refs.values()) {
      ref.reject(error);
    }
    this.refs.clear();
  }

  /** Sets up response handlers to `recheck agent` process. */
  private handle(): void {
    // Holds the remaining last line of the response.
    let remainingLastLine = "";

    const handleLine = (line: string) => {
      let message;
      try {
        message = JSON.parse(line);
      } catch {
        // The JVM writes its warnings and the report of its crash to the standard output.
        return;
      }

      const { id, method, params, result, error } = message;
      if (method === "log") {
        this.refs.get(params.id)?.subscribe?.(decodeString(params.message));
        return;
      }

      const ref = this.refs.get(id) ?? null;
      if (ref === null) {
        return;
      }

      if (result !== undefined) {
        ref.resolve(result);
        this.unregisterRef(id);
        return;
      }

      if (error !== undefined) {
        ref.reject(new Error(error.message));
        this.unregisterRef(id);
      }
    };

    // Decodes a character split between chunks too.
    this.child.stdout!.setEncoding("utf-8");
    this.child.stdout!.on("data", (text: string) => {
      const lines = text.split("\n");
      const hasNewline = lines.length > 1;

      /* c8 ignore next */
      const lastLine = lines.pop() ?? "";
      const firstLine = lines.shift() ?? "";

      if (hasNewline) {
        lines.unshift(remainingLastLine + firstLine);
        remainingLastLine = "";
      }

      for (const line of lines) {
        handleLine(line);
      }

      remainingLastLine += lastLine;
    });
  }

  /** Registers the given reference. */
  private registerRef(id: number, ref: Ref): void {
    this.refs.set(id, ref);

    if (this.refs.size === 1) {
      this.child.ref();
    }
  }

  /** Removes a registration of the given ID reference. */
  private unregisterRef(id: number): void {
    this.refs.delete(id);

    if (this.refs.size === 0) {
      this.child.unref();
    }
  }

  /** Kills the `agent` process. */
  public kill(): void {
    this.close(new Error("recheck agent is killed"));
  }
}

/** Starts `recheck agent` with the given command and command-line arguments. */
export async function start(
  command: string,
  args: string[] = [],
  stdio: (StdioPipe | StdioNull)[] = ["pipe", "pipe", "inherit"],
): Promise<Agent> {
  const child = spawn(command, args, {
    windowsHide: true,
    stdio,
  });

  // Remove references from the child process.
  child.unref();
  /* c8 ignore next 9 */
  if ((child.stdin as any)?.unref) {
    (child.stdin as any).unref();
  }
  if ((child.stdout as any)?.unref) {
    (child.stdout as any).unref();
  }
  if ((child.stderr as any)?.unref) {
    (child.stderr as any).unref();
  }

  // Waits `ping` method response.
  const agent = new Agent(child);
  try {
    await agent.request("ping", {}).promise;
  } catch (err) {
    agent.kill();
    throw err;
  }
  return agent;
}

/** Checks a given regular expression on the `agent`. */
export async function check(
  agent: Agent,
  source: string,
  flags: string,
  params: Parameters & HasAbortSignal = {},
): Promise<Diagnostics> {
  return decodeDiagnostics(
    await call(agent, "check", source, flags, {}, params),
  );
}

/** Repairs a given regular expression on the `agent`. */
export async function repair(
  agent: Agent,
  source: string,
  flags: string,
  params: RepairParameters & HasAbortSignal = {},
): Promise<Rx> {
  const { keep, ...rest } = params;
  return decodeRx(await call(agent, "repair", source, flags, { keep }, rest));
}

/** Sends a request of the method with the arguments and the parameters to the `agent`, unless it is aborted already. */
async function call(
  agent: Agent,
  method: "check" | "repair",
  source: string,
  flags: string,
  args: Record<string, unknown>,
  params: Parameters & HasAbortSignal,
): Promise<any> {
  const newParams = { ...params };

  // Drops `signal` parameter from `newParams`.
  const signal = newParams.signal ?? null;
  if (signal) {
    delete newParams.signal;
  }

  // The agent may answer a request before it reads the cancel.
  if (signal?.aborted) {
    return cancelledResult(method, source, flags, newParams);
  }

  // Drops `logger` parameter from `newParams`.
  const logger = newParams.logger ?? null;
  if (logger) {
    newParams.logger = {} as any;
  }

  // Sends the method request.
  const { id, promise } = agent.request(
    method,
    { source, flags, ...args, params: newParams },
    logger,
  );

  const onabort = () => {
    agent.notify("cancel", { id });
  };
  signal?.addEventListener("abort", onabort);

  try {
    return await promise;
  } finally {
    // The signal may live longer than the request.
    signal?.removeEventListener("abort", onabort);
  }
}
