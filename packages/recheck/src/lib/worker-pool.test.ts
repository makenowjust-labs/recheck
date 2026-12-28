import { WorkerPool } from "./worker-pool";

import type { DialectParameter } from "../..";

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
    dialect: { name: "perl", source: "string" },
  });
  expect(diagnostics).toEqual({
    source: "^(a|a)*$",
    flags: "",
    dialect: { name: "perl", utf8: true, source: "string", usage: "match" },
    unitMode: null,
    status: "unknown",
    error: { kind: "cancel" },
    upperBound: null,
    refutedAttacks: [],
  });
});

test("check: with abort (the usage)", async () => {
  const pool = start();

  const signal = AbortSignal.abort();
  const usageOf = async (flags: string, dialect?: DialectParameter) =>
    (await pool.check("a", flags, { signal, dialect })).dialect.usage;
  expect(await usageOf("")).toBe("match");
  expect(await usageOf("gi")).toBe("match-loop");
  expect(await usageOf("g", "perl")).toBe("match-loop");
  expect(await usageOf("g", "pcre")).toBe("match");
  expect(await usageOf("g", { name: "javascript", usage: "match" })).toBe(
    "match",
  );
  expect(await usageOf("", { name: "perl", usage: "match-loop" })).toBe(
    "match-loop",
  );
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

test("kill", async () => {
  const pool = start();
  const promise = pool.check("^(a|a)*$", "");
  pool.kill();
  expect((await promise).status).toBe("unknown");
});
