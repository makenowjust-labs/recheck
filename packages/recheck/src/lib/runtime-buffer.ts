const STATE = 0;
const STOP = 1;
const CODE = 2;
const OUT_LENGTH = 3;
const ERR_LENGTH = 4;

const WAITING = 0;
const STARTED = 1;
const DONE = 2;

const HEADER_SIZE = 32;
const OUTPUT_SIZE = 1 << 16;

/**
 * RuntimeBuffer is the memory that the runner shares with the runtime worker for a run.
 *
 * The runtime worker writes the state, the exit code and the outputs of the run, and the runner writes the stop flag.
 * The outputs are cut at 64 KiB each.
 */
export class RuntimeBuffer {
  readonly memory: SharedArrayBuffer;

  private readonly header: Int32Array;
  private readonly out: Uint8Array;
  private readonly err: Uint8Array;

  constructor(
    memory: SharedArrayBuffer = new SharedArrayBuffer(
      HEADER_SIZE + 2 * OUTPUT_SIZE,
    ),
  ) {
    this.memory = memory;
    this.header = new Int32Array(memory, 0, HEADER_SIZE / 4);
    this.out = new Uint8Array(memory, HEADER_SIZE, OUTPUT_SIZE);
    this.err = new Uint8Array(memory, HEADER_SIZE + OUTPUT_SIZE, OUTPUT_SIZE);
  }

  /** Clears the buffer for the next run. */
  reset(): void {
    this.header.fill(0);
  }

  /** Whether the runner told the run to stop. */
  get isStopped(): boolean {
    return Atomics.load(this.header, STOP) !== 0;
  }

  /** Tells the run to stop. */
  stop(): void {
    Atomics.store(this.header, STOP, 1);
  }

  /** Appends the line to the standard output of the run. */
  print(line: string): void {
    this.append(this.out, OUT_LENGTH, `${line}\n`);
  }

  /** Marks the run as started, from which its timeout counts. */
  start(): void {
    Atomics.compareExchange(this.header, STATE, WAITING, STARTED);
    Atomics.notify(this.header, STATE);
  }

  /** Marks the run as done with the exit code and the standard error. */
  finish(code: number, err: string): void {
    this.append(this.err, ERR_LENGTH, err);
    Atomics.store(this.header, CODE, code);
    Atomics.store(this.header, STATE, DONE);
    Atomics.notify(this.header, STATE);
  }

  /** Blocks until the run is started or done, and returns whether it is within the timeout in milliseconds. */
  waitStart(timeout?: number): boolean {
    return this.waitState(STARTED, timeout);
  }

  /** Blocks until the run is done, and returns whether it is within the timeout in milliseconds. */
  waitDone(timeout?: number): boolean {
    return this.waitState(DONE, timeout);
  }

  private waitState(expected: number, timeout: number = Infinity): boolean {
    const end = performance.now() + timeout;
    // The notification of the previous run can wake this wait, so the state decides the end.
    for (;;) {
      const state = Atomics.load(this.header, STATE);
      if (state >= expected) return true;
      const rest = end - performance.now();
      if (rest <= 0) return false;
      Atomics.wait(this.header, STATE, state, rest);
    }
  }

  /** The exit code of the run that is done. */
  get code(): number {
    return Atomics.load(this.header, CODE);
  }

  /** The standard output of the run so far. */
  get output(): string {
    return this.read(this.out, OUT_LENGTH);
  }

  /** The standard error of the run that is done. */
  get error(): string {
    return this.read(this.err, ERR_LENGTH);
  }

  private append(bytes: Uint8Array, index: number, text: string): void {
    const length = Atomics.load(this.header, index);
    const encoded = new TextEncoder()
      .encode(text)
      .subarray(0, bytes.length - length);
    bytes.set(encoded, length);
    Atomics.store(this.header, index, length + encoded.length);
  }

  private read(bytes: Uint8Array, index: number): string {
    // `TextDecoder` does not take a view of a shared memory, so the bytes are copied.
    return new TextDecoder().decode(
      bytes.slice(0, Atomics.load(this.header, index)),
    );
  }
}
