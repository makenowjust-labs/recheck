import { getEventListeners } from "node:events";
import { setTimeout as sleep } from "node:timers/promises";
import { fileURLToPath } from "node:url";

import {
  check as checkAgent,
  repair as repairAgent,
  start as startAgent,
  Agent,
} from "./agent";

import type { StdioNull, StdioPipe } from "child_process";

const invalid = fileURLToPath(new URL("__test__/invalid.js", import.meta.url));
const testAgent = fileURLToPath(
  new URL("__test__/test-agent.js", import.meta.url),
);

let agent: Agent | null = null;
const start = async (
  command: string,
  args: string[] = [],
  stdio: (StdioPipe | StdioNull)[] = ["pipe", "pipe", "inherit"],
) => {
  agent = await startAgent(command, args, stdio);
  return agent;
};

afterEach(() => {
  agent?.kill();
  agent = null;
});

test("start", async () => {
  await expect(start("node", [testAgent])).resolves.toBeInstanceOf(Agent);
});

test("start: invalid", async () => {
  await expect(
    start("node", [invalid], ["pipe", "pipe", "ignore"]),
  ).rejects.toThrow();
});

test("start: unknown command", async () => {
  await expect(start("recheck-unknown-command")).rejects.toThrow("ENOENT");
});

test("start: the process is killed on a ping error", async () => {
  const error = await start("node", [testAgent, "ping-error"]).catch(
    (err) => err,
  );
  const pid = Number(error.message);
  expect(pid).toBeGreaterThan(0);

  const isRunning = () => {
    try {
      return process.kill(pid, 0);
    } catch {
      return false;
    }
  };
  try {
    for (let i = 0; i < 200 && isRunning(); i++) {
      await sleep(10);
    }
    expect(isRunning()).toBe(false);
  } finally {
    if (isRunning()) {
      process.kill(pid);
    }
  }
});

test("Agent#request", async () => {
  const agent = await start("node", [testAgent]);
  const { id, promise } = agent.request("test-request", {});
  expect(id).toBe(1);
  await expect(promise).resolves.toBe(0);
});

test("Agent#request: with message", async () => {
  expect.assertions(3);

  const agent = await start("node", [testAgent]);
  const subscribe = (message: string) => expect(message).toBe("message");
  const { id, promise } = agent.request("test-request", {}, subscribe);
  expect(id).toBe(1);
  await expect(promise).resolves.toBe(0);
});

test("Agent#notify", async () => {
  const agent = await start("node", [testAgent]);
  await agent.notify("test-notify", {});
  await expect(agent.request("test-request", {}).promise).resolves.toBe(1);
});

test("Agent#kill", async () => {
  const agent = await start("node", [testAgent]);
  const running = checkAgent(agent, "test", "");
  expect(agent.isClosed).toBe(false);
  agent.kill();
  expect(agent.isClosed).toBe(true);
  await expect(running).rejects.toThrow("recheck agent is killed");
});

test("check: the process ends", async () => {
  const agent = await start("node", [testAgent]);
  const { signal } = new AbortController();
  const message = "recheck agent is closed (exit code: 3)";
  const running = [
    checkAgent(agent, "test-exit", "", { signal }),
    checkAgent(agent, "test", "", { signal }),
  ];
  for (const { status, reason } of (await Promise.allSettled(running)) as any) {
    expect([status, reason.message]).toEqual(["rejected", message]);
  }
  expect(getEventListeners(signal, "abort")).toEqual([]);
  expect(agent.isClosed).toBe(true);

  await expect(checkAgent(agent, "test", "", { signal })).rejects.toThrow(
    message,
  );
  expect(getEventListeners(signal, "abort")).toEqual([]);
});

test("check: the process no longer reads", async () => {
  const agent = await start("node", [testAgent]);
  (agent as any).child.stdin.destroy(new Error("write EPIPE"));
  await expect(checkAgent(agent, "test", "")).rejects.toThrow();
  expect(agent.isClosed).toBe(true);
});

test("check", async () => {
  const agent = await start("node", [testAgent]);
  await expect(checkAgent(agent, "test", "")).resolves.toEqual({
    status: "safe",
  });
});

test("check: with large output", async () => {
  const agent = await start("node", [testAgent]);
  await expect(checkAgent(agent, "test-large", "")).resolves.toEqual({
    status: "vulnerable",
    attack: { string: "あ".repeat(100_000) },
  });
});

test("check: with error", async () => {
  const agent = await start("node", [testAgent]);
  await expect(checkAgent(agent, "test-error", "")).rejects.toThrow("error");
  await expect(checkAgent(agent, "test", "")).resolves.toEqual({
    status: "safe",
  });
});

test("check: with logger", async () => {
  expect.assertions(2);

  const agent = await start("node", [testAgent]);
  const logger = (message: string) => expect(message).toBe("message");
  await expect(checkAgent(agent, "test", "", { logger })).resolves.toEqual({
    status: "safe",
  });
});

test("check: the abort handler is removed after the check", async () => {
  const agent = await start("node", [testAgent]);
  const { signal } = new AbortController();
  await checkAgent(agent, "test", "", { signal });
  await expect(checkAgent(agent, "test-error", "", { signal })).rejects.toThrow(
    "error",
  );
  expect(getEventListeners(signal, "abort")).toEqual([]);
});

test("repair", async () => {
  const agent = await start("node", [testAgent]);
  await expect(repairAgent(agent, "test", "")).resolves.toEqual({
    status: "safe",
    keep: null,
  });
  await expect(
    repairAgent(agent, "test", "", { keep: ["year"] }),
  ).resolves.toEqual({ status: "safe", keep: ["year"] });
});

test("check: with abort (1)", async () => {
  const agent = await start("node", [testAgent]);
  const signal = AbortSignal.abort();
  await expect(checkAgent(agent, "test", "", { signal })).resolves.toEqual({
    source: "test",
    flags: "",
    dialect: { name: "javascript" },
    unitMode: null,
    usage: null,
    status: "unknown",
    error: { kind: "cancel" },
    upperBound: null,
    refutedAttacks: [],
  });
  // The next ID after the one of `ping` tells that no request is sent.
  const { id, promise } = agent.request("test-request", {});
  await promise;
  expect(id).toBe(1);
});

test("repair: with abort", async () => {
  const agent = await start("node", [testAgent]);
  const signal = AbortSignal.abort();
  await expect(repairAgent(agent, "test", "", { signal })).resolves.toEqual({
    source: "test",
    flags: "",
    dialect: { name: "javascript" },
    status: "unknown",
    error: { kind: "cancel" },
  });
});

test("check: with abort (2)", async () => {
  const agent = await start("node", [testAgent]);
  const controller = new AbortController();
  const signal = controller.signal;
  const run = checkAgent(agent, "test", "", { signal });
  setTimeout(() => controller.abort(), 10);
  await expect(run).resolves.toEqual({ status: "unknown" });
});
