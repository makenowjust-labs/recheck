import { compressToEncodedURIComponent } from "lz-string";

import { parseParams } from "./params";
import {
  decode,
  describeRuntimeAttack,
  encode,
  hotspotOf,
  makeSnapshot,
  sameRequest,
  summarize,
} from "./permalink";

import type { Diagnostics } from "recheck";
import type { Build } from "./builds";
import type { Snapshot } from "./permalink";

const build: Build = { type: "release", version: "4.6.1" };
const params = parseParams({}, build);
const date = "2026-10-25T00:00:00.000Z";

const safe: Snapshot = {
  v: 1,
  build,
  input: "/a/",
  params,
  result: { status: "safe", source: "a", flags: "", checker: "automaton" },
  time: 12,
  date,
};

const vulnerable: Snapshot = {
  ...safe,
  input: "/^(a|a)*$/",
  result: {
    status: "vulnerable",
    source: "^(a|a)*$",
    flags: "",
    checker: "automaton",
    complexity: { type: "exponential", summary: "exponential" },
    attackPattern: "'a'.repeat(1000) + '\\x00'",
    hotspot: [
      { start: 2, end: 3, temperature: "heat" },
      { start: 4, end: 5, temperature: "normal" },
    ],
  },
};

describe("makeSnapshot", () => {
  const snapshot = (
    input: string,
    result: Diagnostics | { status: "invalid" },
  ) => makeSnapshot({ build, input, params, result, time: 12, date });

  test("records only what the result card shows", () => {
    const diagnostics: Diagnostics = {
      source: "^(a|a)*$",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "vulnerable",
      checker: "automaton",
      complexity: {
        type: "exponential",
        summary: "exponential",
        isFuzz: false,
      },
      attack: {
        pumps: [{ prefix: "", pump: "a", bias: 0 }],
        suffix: "\x00",
        base: 1000,
        string: "a".repeat(1000) + "\x00",
        pattern: "'a'.repeat(1000) + '\\x00'",
      },
      hotspot: [
        { start: 2, end: 3, temperature: "hot" },
        { start: 4, end: 5, temperature: "warm" },
      ],
      runtimeAttack: null,
      upperBound: null,
      refutedAttacks: [],
    };
    expect(snapshot("/^(a|a)*$/", diagnostics)).toEqual(vulnerable);
  });

  test("keeps the upper bound, with the temperatures of the permalinks", () => {
    const diagnostics: Diagnostics = {
      source: "^(a|aa)\\1*$",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "safe",
      checker: "fuzz",
      complexity: { type: "safe", summary: "safe (fuzz)", isFuzz: true },
      upperBound: {
        complexity: {
          type: "exponential",
          summary: "exponential",
          isFuzz: false,
        },
        hotspot: [{ start: 2, end: 3, temperature: "hot" }],
      },
      refutedAttacks: [],
    };
    expect(snapshot("/^(a|aa)\\1*$/", diagnostics).result).toEqual({
      status: "safe",
      source: "^(a|aa)\\1*$",
      flags: "",
      checker: "fuzz",
      upperBound: {
        complexity: { type: "exponential", summary: "exponential" },
        hotspot: [{ start: 2, end: 3, temperature: "heat" }],
      },
    });
  });

  test("records no upper bound for the diagnostics of an older release, which lack it", () => {
    const { upperBound: _, ...older } = {
      source: "a",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "safe",
      checker: "automaton",
      complexity: { type: "safe", summary: "safe", isFuzz: false },
      upperBound: null,
      refutedAttacks: [],
    } satisfies Diagnostics;
    expect(snapshot("/a/", older as unknown as Diagnostics)).toEqual(safe);
  });

  test("keeps the runtime attack and the refuted attacks", () => {
    const attack = {
      pumps: [{ prefix: "", pump: "a", bias: 0 }],
      suffix: "!",
      base: 31,
      string: "a".repeat(31) + "!",
      pattern: "'a'.repeat(31) + '!'",
    };
    const complexity = {
      type: "exponential",
      summary: "exponential",
      isFuzz: false,
    } as const;
    const refuted = {
      runtime: "chrome 142.0.0.0",
      timeout: 100,
      result: { kind: "finish", time: 3 },
      isConfirmed: false,
    } as const;
    const confirmed = {
      runtime: "chrome 142.0.0.0",
      timeout: 100,
      result: { kind: "timeout" },
      isConfirmed: true,
    } as const;
    const diagnostics: Diagnostics = {
      source: "^(a|a)*$",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "vulnerable",
      checker: "fuzz",
      complexity,
      attack,
      hotspot: [],
      runtimeAttack: confirmed,
      upperBound: null,
      refutedAttacks: [
        { complexity, attack, hotspot: [], runtimeAttack: refuted },
      ],
    };
    expect(snapshot("/^(a|a)*$/", diagnostics).result).toMatchObject({
      runtimeAttack: {
        runtime: "chrome 142.0.0.0",
        timeout: 100,
        result: { kind: "timeout" },
      },
      refutedAttacks: [
        {
          complexity: "exponential",
          attackPattern: "'a'.repeat(31) + '!'",
          runtimeAttack: {
            runtime: "chrome 142.0.0.0",
            timeout: 100,
            result: { kind: "finish", time: 3 },
          },
        },
      ],
    });
  });

  test("records no runtime attack for the diagnostics of an older release, which lack them", () => {
    const {
      runtimeAttack: _,
      refutedAttacks: __,
      ...older
    } = {
      source: "^(a|a)*$",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "vulnerable",
      checker: "automaton",
      complexity: {
        type: "exponential",
        summary: "exponential",
        isFuzz: false,
      },
      attack: {
        pumps: [{ prefix: "", pump: "a", bias: 0 }],
        suffix: "\x00",
        base: 1000,
        string: "a".repeat(1000) + "\x00",
        pattern: "'a'.repeat(1000) + '\\x00'",
      },
      hotspot: [
        { start: 2, end: 3, temperature: "hot" },
        { start: 4, end: 5, temperature: "warm" },
      ],
      runtimeAttack: null,
      upperBound: null,
      refutedAttacks: [],
    } satisfies Diagnostics;
    expect(snapshot("/^(a|a)*$/", older as unknown as Diagnostics)).toEqual(
      vulnerable,
    );
  });

  test("keeps the source, the flags and the checker of a safe result", () => {
    const diagnostics: Diagnostics = {
      source: "a",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: "utf16",
      usage: "match",
      status: "safe",
      checker: "automaton",
      complexity: { type: "safe", summary: "safe", isFuzz: false },
      upperBound: null,
      refutedAttacks: [],
    };
    expect(snapshot("/a/", diagnostics)).toEqual(safe);
  });

  test("keeps the input of an invalid request", () => {
    expect(snapshot("a", { status: "invalid" }).result).toEqual({
      status: "invalid",
      input: "a",
    });
  });

  test("keeps the error message only when there is one", () => {
    const unknown: Diagnostics = {
      source: "a",
      flags: "",
      dialect: { name: "javascript" },
      unitMode: null,
      usage: null,
      status: "unknown",
      error: { kind: "timeout" },
      upperBound: null,
      refutedAttacks: [],
    };
    expect(snapshot("/a/", unknown).result).toEqual({
      status: "unknown",
      source: "a",
      flags: "",
      error: { kind: "timeout" },
    });
    expect(
      snapshot("/a/", {
        ...unknown,
        checker: "fuzz",
        upperBound: {
          complexity: { type: "linear", summary: "linear", isFuzz: false },
          hotspot: [],
        },
      }).result,
    ).toEqual({
      status: "unknown",
      source: "a",
      flags: "",
      checker: "fuzz",
      error: { kind: "timeout" },
      upperBound: {
        complexity: { type: "linear", summary: "linear" },
        hotspot: [],
      },
    });
    expect(
      snapshot("/a/", {
        ...unknown,
        checker: "fuzz",
        error: { kind: "unsupported", message: "lookbehind" },
      }).result,
    ).toEqual({
      status: "unknown",
      source: "a",
      flags: "",
      checker: "fuzz",
      error: { kind: "unsupported", message: "lookbehind" },
    });
  });
});

describe("encode and decode", () => {
  test("round-trips a snapshot through the hash", () => {
    for (const snapshot of [safe, vulnerable]) {
      const hash = encode(snapshot);
      expect(hash).toMatch(/^r=[A-Za-z0-9+\-$]+$/);
      expect(decode(hash)).toEqual(snapshot);
      expect(decode(`#${hash}`)).toEqual(snapshot);
    }
  });

  test("returns null for anything that is not a snapshot", () => {
    expect(decode("")).toBeNull();
    expect(decode("#")).toBeNull();
    expect(decode("#foo")).toBeNull();
    expect(decode("#r=")).toBeNull();
    expect(decode("#r=not-a-compressed-string")).toBeNull();
    expect(
      decode(`#r=${compressToEncodedURIComponent(JSON.stringify({ v: 2 }))}`),
    ).toBeNull();
  });
});

describe("sameRequest", () => {
  test("requires the same input and parameters", () => {
    expect(sameRequest(safe, safe.input, params, build)).toBe(true);
    expect(sameRequest(safe, "/b/", params, build)).toBe(false);
    expect(
      sameRequest(
        safe,
        safe.input,
        parseParams({ checker: "fuzz" }, build),
        build,
      ),
    ).toBe(false);
  });

  test("counts a parameter of a newer build as recorded with its default", () => {
    const newer: Build = { type: "release", version: "5.0.0-beta.1" };
    expect(sameRequest(safe, safe.input, parseParams({}, newer), newer)).toBe(
      true,
    );
    expect(
      sameRequest(
        safe,
        safe.input,
        parseParams({ dialect: "ruby" }, newer),
        newer,
      ),
    ).toBe(false);
    expect(
      sameRequest(
        safe,
        safe.input,
        parseParams({ logger: "on" }, build),
        build,
      ),
    ).toBe(false);
  });

  test("rejects a parameter that the build does not have", () => {
    const recorded: Snapshot = {
      ...safe,
      params: { ...params, ...parseParams({}, { type: "dev" }) },
    };
    expect(sameRequest(recorded, safe.input, params, build)).toBe(false);
  });
});

describe("hotspotOf", () => {
  test("maps the temperatures of the permalinks to those of Diagnostics", () => {
    const { result } = vulnerable;
    expect(result.status === "vulnerable" && hotspotOf(result)).toEqual([
      { start: 2, end: 3, temperature: "hot" },
      { start: 4, end: 5, temperature: "warm" },
    ]);
    expect(
      hotspotOf({
        hotspot: [
          { start: 0, end: 1, temperature: "normal" },
          { start: 1, end: 2, temperature: "cold" },
        ],
      }),
    ).toEqual([
      { start: 0, end: 1, temperature: "warm" },
      { start: 1, end: 2, temperature: "cold" },
    ]);
  });
});

describe("summarize", () => {
  test("includes the complexity only for vulnerable results", () => {
    expect(summarize(safe.result)).toBe("safe");
    expect(summarize(vulnerable.result)).toBe("vulnerable (exponential)");
    expect(summarize({ status: "invalid", input: "a" })).toBe("invalid");
  });
});

describe("describeRuntimeAttack", () => {
  test("describes the result, the runtime and the timeout", () => {
    const runtime = "ruby 4.0.9 (wasm32-wasi)";
    expect(
      describeRuntimeAttack({
        runtime,
        timeout: 100,
        result: { kind: "finish", time: 3 },
      }),
    ).toBe(
      "refuted (finished in 3 ms on ruby 4.0.9 (wasm32-wasi), timeout: 100 ms)",
    );
    expect(
      describeRuntimeAttack({
        runtime,
        timeout: null,
        result: { kind: "timeout" },
      }),
    ).toBe("confirmed (timed out on ruby 4.0.9 (wasm32-wasi), timeout: none)");
    expect(
      describeRuntimeAttack({
        runtime: "php 8.5",
        timeout: 100,
        result: { kind: "engine-limit", message: "Backtrack limit exhausted" },
      }),
    ).toBe(
      "confirmed (engine limit: Backtrack limit exhausted on php 8.5, timeout: 100 ms)",
    );
    expect(
      describeRuntimeAttack({
        runtime: "chrome 142.0.0.0",
        timeout: 100,
        result: {
          kind: "engine-error",
          message: "Maximum call stack size exceeded",
        },
      }),
    ).toBe(
      "refuted (engine error: Maximum call stack size exceeded on chrome 142.0.0.0, timeout: 100 ms)",
    );
  });
});
