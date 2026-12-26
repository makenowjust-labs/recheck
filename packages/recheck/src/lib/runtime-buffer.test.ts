import { Worker } from "node:worker_threads";

import { RuntimeBuffer } from "./runtime-buffer";

test("RuntimeBuffer: a run", () => {
  const buffer = new RuntimeBuffer();
  const worker = new RuntimeBuffer(buffer.memory);
  expect(buffer.waitStart(1)).toBe(false);
  expect(buffer.waitDone(1)).toBe(false);

  worker.print("foo");
  worker.start();
  expect(buffer.waitStart()).toBe(true);
  expect(buffer.waitDone(1)).toBe(false);
  expect(buffer.output).toBe("foo\n");

  worker.print("bar");
  worker.finish(3, "error\n");
  expect(buffer.waitDone()).toBe(true);
  expect(buffer.code).toBe(3);
  expect(buffer.output).toBe("foo\nbar\n");
  expect(buffer.error).toBe("error\n");

  buffer.reset();
  expect(buffer.waitStart(1)).toBe(false);
  expect(buffer.output).toBe("");
  expect(buffer.error).toBe("");
});

test("RuntimeBuffer: a run done without the start", () => {
  const buffer = new RuntimeBuffer();
  buffer.finish(1, "");
  buffer.start();
  expect(buffer.waitStart()).toBe(true);
  expect(buffer.waitDone()).toBe(true);
});

test("RuntimeBuffer: a notification without a change of the state", async () => {
  const buffer = new RuntimeBuffer();
  const worker = new Worker(
    `const header = new Int32Array(require("node:worker_threads").workerData);
     while (Atomics.notify(header, 0) === 0);`,
    { eval: true, workerData: buffer.memory },
  );
  const exit = new Promise((resolve) => worker.once("exit", resolve));
  await new Promise((resolve) => worker.once("online", resolve));
  expect(buffer.waitStart(1000)).toBe(false);
  await exit;
});

test("RuntimeBuffer: stop", () => {
  const buffer = new RuntimeBuffer();
  const worker = new RuntimeBuffer(buffer.memory);
  expect(worker.isStopped).toBe(false);
  buffer.stop();
  expect(worker.isStopped).toBe(true);
  buffer.reset();
  expect(worker.isStopped).toBe(false);
});

test("RuntimeBuffer: long outputs", () => {
  const buffer = new RuntimeBuffer();
  buffer.print("x".repeat(100000));
  buffer.print("y");
  buffer.finish(0, "z".repeat(100000));
  expect(buffer.output).toBe("x".repeat(65536));
  expect(buffer.error).toBe("z".repeat(65536));
});
