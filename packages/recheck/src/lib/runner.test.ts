import { jest } from "@jest/globals";

import { Runner } from "./runner";
import { RuntimeBuffer } from "./runtime-buffer";

/** Returns a function creating a worker that answers a request by `respond` at once, with the mock of `terminate`. */
const fakeWorker = (
  respond: (buffer: RuntimeBuffer, request: any) => void,
): [() => Worker, jest.Mock, any[]] => {
  const terminate = jest.fn();
  const requests: any[] = [];
  const createWorker = () => {
    let buffer: RuntimeBuffer | null = null;
    let ready = (): void => undefined;
    return {
      addEventListener(name: string, callback: () => void) {
        if (name === "message") ready = callback;
      },
      postMessage(request: any) {
        if (request.type === "start") {
          buffer = new RuntimeBuffer(request.memory);
          queueMicrotask(ready);
        } else {
          requests.push(request);
          respond(buffer!, request);
        }
      },
      terminate,
    } as any as Worker;
  };
  return [createWorker, terminate, requests];
};

const finish = (buffer: RuntimeBuffer): void => {
  buffer.print("start");
  buffer.start();
  buffer.print("time 1");
  buffer.finish(0, "warning\n");
};

test("Runner: isAvailable", async () => {
  const [createWorker] = fakeWorker(finish);
  const runner = new Runner(createWorker);
  expect(runner.isAvailable("browser")).toBe(false);
  await runner.start();
  expect(runner.isAvailable("browser")).toBe(true);
  expect(runner.isAvailable("ruby")).toBe(false);
  expect(runner.isAvailable("ruby", "ruby.wasm")).toBe(true);
});

test("Runner: start without a worker", async () => {
  const runner = new Runner(() => {
    throw new Error("forbidden");
  });
  await runner.start();
  expect(runner.isAvailable("browser")).toBe(false);
  expect(runner.run("browser", [], undefined, "", "start", 1, 1)).toEqual({
    code: 1,
    out: "",
    err: "The runtime worker is not running.",
  });
});

test("Runner: start twice", async () => {
  const createWorker = jest.fn(fakeWorker(finish)[0]);
  const runner = new Runner(createWorker);
  await runner.start();
  await runner.start();
  expect(createWorker).toHaveBeenCalledTimes(1);
});

test("Runner: load", async () => {
  const [createWorker, terminate, requests] = fakeWorker((buffer, { url }) =>
    url === "ruby.wasm"
      ? buffer.finish(0, "")
      : buffer.finish(1, `cannot load ${url}: 404 Not Found`),
  );
  const runner = new Runner(createWorker);
  await runner.start();
  expect(runner.load("browser")).toBe(null);
  expect(runner.load("ruby")).toBe(null);
  expect(requests).toEqual([]);
  expect(runner.load("ruby", "ruby.wasm")).toBe(null);
  expect(requests).toEqual([{ type: "load", url: "ruby.wasm" }]);
  expect(runner.load("ruby", "missing.wasm")).toBe(
    "cannot load missing.wasm: 404 Not Found",
  );
  expect(terminate).not.toHaveBeenCalled();
});

test("Runner: load without the end in time", async () => {
  const buffers: RuntimeBuffer[] = [];
  const [createWorker, terminate] = fakeWorker((buffer) => {
    buffers.push(buffer);
  });
  const runner = new Runner(createWorker);
  await runner.start();
  expect(runner.load("ruby", "ruby.wasm", 10)).toBe(
    "cannot load ruby.wasm: timed out",
  );
  expect(terminate).toHaveBeenCalledTimes(1);
  expect(runner.isAvailable("browser")).toBe(false);
  await runner.start();
  expect(runner.isAvailable("browser")).toBe(true);
  runner.load("ruby", "ruby.wasm", 10);
  expect(buffers[1]!.memory).not.toBe(buffers[0]!.memory);
});

test("Runner: run", async () => {
  const [createWorker, terminate, requests] = fakeWorker(finish);
  const runner = new Runner(createWorker);
  await runner.start();
  expect(
    runner.run("ruby", ["-"], "ruby.wasm", "input", "start", undefined, 10),
  ).toEqual({ code: 0, out: "start\ntime 1\n", err: "warning\n" });
  expect(requests).toEqual([
    {
      type: "run",
      command: "ruby",
      args: ["-"],
      url: "ruby.wasm",
      input: "input",
      marker: "start",
    },
  ]);
  expect(terminate).not.toHaveBeenCalled();
});

test("Runner: run without the start in time", async () => {
  const [createWorker, terminate] = fakeWorker((buffer) => buffer.print("x"));
  const runner = new Runner(createWorker);
  await runner.start();
  expect(runner.run("browser", [], undefined, "", "start", 10, 10)).toEqual({
    code: null,
    out: "x\n",
    err: "",
  });
  expect(terminate).toHaveBeenCalledTimes(1);
  expect(runner.isAvailable("browser")).toBe(false);
});

test("Runner: run over the limit after the start", async () => {
  const [createWorker, terminate] = fakeWorker((buffer) => buffer.start());
  const runner = new Runner(createWorker);
  await runner.start();
  const start = performance.now();
  expect(runner.run("browser", [], undefined, "", "start", 10, 60000)).toEqual({
    code: null,
    out: "",
    err: "",
  });
  expect(performance.now() - start).toBeLessThan(30000);
  expect(terminate).toHaveBeenCalledTimes(1);
}, 90000);

test("Runner: run without the end in time", async () => {
  // The fake command does not end even when it is told to stop.
  const [createWorker, terminate] = fakeWorker((buffer) => {
    buffer.print("start");
    buffer.start();
  });
  const runner = new Runner(createWorker);
  await runner.start();
  expect(
    runner.run("python3", [], "python.wasm", "", "start", undefined, 10),
  ).toEqual({ code: null, out: "start\n", err: "" });
  expect(terminate).toHaveBeenCalledTimes(1);
  expect(runner.isAvailable("browser")).toBe(false);
});
