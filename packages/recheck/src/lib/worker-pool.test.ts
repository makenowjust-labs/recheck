import { getEventListeners } from "node:events";

import { WorkerPool } from "./worker-pool";

let pool: WorkerPool | null = null;
const start = (size: number = 1) => {
  pool = new WorkerPool(size);
  return pool;
};

afterEach(() => {
  pool?.kill();
});

test("check", async () => {
  const pool = start();

  const diagnostics = await pool.check("^(a|a)*$", "");
  expect(diagnostics.status).toBe("vulnerable");
});

test("check: with error", async () => {
  const pool = start();

  await expect(pool.check("test-error", "")).rejects.toThrow("error");
  const diagnostics = await pool.check("^(a|a)*$", "");
  expect(diagnostics.status).toBe("vulnerable");
});

test("check: with logger", async () => {
  expect.assertions(2);

  const pool = start();

  const logger = (message: string) => expect(message).toBe("message");
  const diagnostics = await pool.check("^(a|a)*$", "", { logger });
  expect(diagnostics.status).toBe("vulnerable");
});

test("check: with abort (1)", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  controller.abort();
  const diagnostics = await pool.check("^(a|a)*$", "", { signal });
  expect(diagnostics.status).toBe("unknown");
});

test("check: with abort (2)", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  const promise = pool.check("^(a|a)*$", "", { signal });
  setTimeout(() => controller.abort(), 10);
  expect((await promise).status).toBe("unknown");
});

test("check: with abort (3)", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  controller.abort();
  const diagnostics = await pool.check("^(a|a)*$", "", {
    signal,
    dialect: { name: "perl", source: "string", usage: "match-loop" },
  });
  expect(diagnostics).toEqual({
    source: "^(a|a)*$",
    flags: "",
    dialect: { name: "perl", utf8: true, source: "string" },
    unitMode: null,
    usage: null,
    status: "unknown",
    error: { kind: "cancel" },
    upperBound: null,
    refutedAttacks: [],
  });
});

test("check: with abort while waiting", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  const settled: string[] = [];
  const record = (name: string) => (diagnostics: { status: string }) => {
    settled.push(`${name}: ${diagnostics.status}`);
  };
  const promises = [
    pool.check("^(a|a)*$", "").then(record("running")),
    pool.check("^(a|a)*$", "", { signal }).then(record("aborted")),
    pool.check("^(a|a)*$", "").then(record("waiting")),
  ];
  controller.abort();
  await Promise.all(promises);
  expect(settled).toEqual([
    "aborted: unknown",
    "running: vulnerable",
    "waiting: vulnerable",
  ]);
});

test("check: with abort of a shared signal", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  const promises = [];
  for (let i = 0; i < 3; i++) {
    promises.push(pool.check("^(a|a)*$", "", { signal }));
  }
  const last = pool.check("^(a|a)*$", "");
  controller.abort();
  const diagnostics = await Promise.all(promises);
  expect(diagnostics.map((d) => d.status)).toEqual([
    "unknown",
    "unknown",
    "unknown",
  ]);
  expect((await last).status).toBe("vulnerable");
});

test("check: with abort of a signal shared by many requests", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  const promises = [];
  for (let i = 0; i < 20000; i++) {
    promises.push(pool.check("^(a|a)*$", "", { signal }));
  }
  const last = pool.check("^(a|a)*$", "");
  controller.abort();
  const diagnostics = await Promise.all(promises);
  expect(new Set(diagnostics.map((d) => d.status))).toEqual(
    new Set(["unknown"]),
  );
  expect((await last).status).toBe("vulnerable");
});

test("repair", async () => {
  const pool = start();

  const rx = await pool.repair("^(a+)+$", "", { keep: "match" });
  expect(rx).toEqual({ status: "safe", method: "repair", keep: "match" });
});

test("repair: with abort", async () => {
  const pool = start();

  const controller = new AbortController();
  const signal = controller.signal;
  controller.abort();
  const rx = await pool.repair("^(a+)+$", "", { signal });
  expect(rx).toEqual({
    source: "^(a+)+$",
    flags: "",
    dialect: { name: "javascript" },
    status: "unknown",
    error: { kind: "cancel" },
  });
});

test("check: parallel", async () => {
  const pool = start(2);

  const promises = [];
  for (let i = 0; i < 3; i++) {
    promises.push(pool.check("^(a|a)*$", ""));
  }
  const dianostices = await Promise.all(promises);
  expect(dianostices.map((d) => d.status)).toEqual([
    "vulnerable",
    "vulnerable",
    "vulnerable",
  ]);
});

test("check: with a crash of the worker", async () => {
  const pool = start();

  const { signal } = new AbortController();
  const crashed = pool.check("test-crash", "", { signal });
  const waiting = pool.check("^(a|a)*$", "");
  await expect(crashed).rejects.toThrow("crash");
  expect(getEventListeners(signal, "abort")).toEqual([]);
  expect((await waiting).status).toBe("vulnerable");
});

test("check: with a crash of the worker without an error object", async () => {
  const pool = start();

  const crashed = pool.check("test-crash-null", "");
  const waiting = pool.check("^(a|a)*$", "");
  await expect(crashed).rejects.toThrow("recheck worker is closed");
  expect((await waiting).status).toBe("vulnerable");
});

test("check: with an exit of the worker", async () => {
  const pool = start();

  const { signal } = new AbortController();
  const exited = pool.check("test-exit", "", { signal });
  const waiting = pool.check("^(a|a)*$", "");
  await expect(exited).rejects.toThrow(
    "recheck worker is closed (exit code: 1)",
  );
  expect(getEventListeners(signal, "abort")).toEqual([]);
  expect((await waiting).status).toBe("vulnerable");
});

test("check: with a worker that the page forbids", async () => {
  pool = new WorkerPool(1, () => {
    throw new Error("forbidden");
  });

  const { signal } = new AbortController();
  const promises = [
    pool.check("^(a|a)*$", "", { signal }),
    pool.check("^(a|a)*$", "", { signal }),
  ];
  for (const { status, reason } of (await Promise.allSettled(
    promises,
  )) as any) {
    expect([status, reason.message]).toEqual(["rejected", "forbidden"]);
  }
  expect(getEventListeners(signal, "abort")).toEqual([]);
});

test("check: with a parameter that JSON cannot have", async () => {
  const pool = start();

  const params = { timeout: 1n as any };
  await expect(pool.check("^(a|a)*$", "", params)).rejects.toThrow(TypeError);
  const diagnostics = await pool.check("^(a|a)*$", "");
  expect(diagnostics.status).toBe("vulnerable");
});

test("kill", async () => {
  const pool = start();
  const promises = [
    pool.check("^(a|a)*$", ""),
    pool.check("^(a|a)*$", ""),
    pool.check("^(a|a)*$", ""),
  ];
  pool.kill();
  const diagnostics = await Promise.all(promises);
  expect(diagnostics.map((d) => d.status)).toEqual([
    "unknown",
    "unknown",
    "unknown",
  ]);
  expect((await pool.check("^(a|a)*$", "")).status).toBe("vulnerable");
});
