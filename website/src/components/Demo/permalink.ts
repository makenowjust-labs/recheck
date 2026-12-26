import {
  compressToEncodedURIComponent,
  decompressFromEncodedURIComponent,
} from "lz-string";

import { parseParams } from "./params";

import type {
  Diagnostics,
  Hotspot,
  RefutedAttack,
  RuntimeAttack,
  UpperBound,
} from "recheck";
import type { Build } from "./builds";
import type { CheckParams } from "./params";

export type InvalidInput = { status: "invalid" };

type Checker = "automaton" | "fuzz";

// The permalinks keep the temperatures of 4.x (`heat` and `normal`), which are now `hot` and `warm`.
type HotspotSnapshot = {
  start: number;
  end: number;
  temperature: "heat" | "normal" | "cold";
}[];

// The permalinks recorded before the upper bound lack it.
export type UpperBoundSnapshot = {
  complexity: {
    type: "linear" | "polynomial" | "exponential";
    summary: string;
  };
  hotspot: HotspotSnapshot;
};

export type RuntimeAttackSnapshot = {
  runtime: string;
  timeout: number | null;
  result:
    | { kind: "finish"; time: number }
    | { kind: "timeout" }
    | { kind: "engine-limit" | "engine-error"; message: string };
};

export type RefutedAttackSnapshot = {
  complexity: string;
  attackPattern: string;
  runtimeAttack: RuntimeAttackSnapshot;
};

// Only what the result card shows is recorded.
// It keeps the permalink format apart from changes of `Diagnostics` and leaves out the expanded attack string.
// The permalinks of the results without a runtime attack lack `runtimeAttack` and `refutedAttacks`.
export type DiagnosticsSnapshot =
  | { status: "invalid"; input: string }
  | {
      status: "safe";
      source: string;
      flags: string;
      checker: Checker;
      upperBound?: UpperBoundSnapshot;
      refutedAttacks?: RefutedAttackSnapshot[];
    }
  | {
      status: "vulnerable";
      source: string;
      flags: string;
      checker: Checker;
      complexity: { type: "polynomial" | "exponential"; summary: string };
      attackPattern: string;
      hotspot: HotspotSnapshot;
      runtimeAttack?: RuntimeAttackSnapshot;
      upperBound?: UpperBoundSnapshot;
      refutedAttacks?: RefutedAttackSnapshot[];
    }
  | {
      status: "unknown";
      source: string;
      flags: string;
      checker?: Checker;
      error: { kind: string; message?: string };
      upperBound?: UpperBoundSnapshot;
      refutedAttacks?: RefutedAttackSnapshot[];
    };

/** A result and everything needed to reproduce it, as stored in a permalink. */
export type Snapshot = {
  v: 1;
  build: Build;
  input: string;
  params: CheckParams;
  result: DiagnosticsSnapshot;
  time: number;
  date: string;
};

const PREFIX = "r=";

const makeSnapshotHotspot = (hotspot: Hotspot[]): HotspotSnapshot =>
  hotspot.map(({ start, end, temperature }) => ({
    start,
    end,
    temperature: ({ hot: "heat", warm: "normal", cold: "cold" } as const)[
      temperature
    ],
  }));

// A missing upper bound is left out, so that the permalink stays short.
// The diagnostics of the releases before the upper bound lack the field.
const makeSnapshotUpperBound = (
  upperBound: UpperBound | null | undefined,
): { upperBound?: UpperBoundSnapshot } => {
  if (upperBound === null || upperBound === undefined) return {};
  const { type, summary } = upperBound.complexity;
  return {
    upperBound: {
      complexity: { type, summary },
      hotspot: makeSnapshotHotspot(upperBound.hotspot),
    },
  };
};

const makeSnapshotRuntimeAttack = ({
  runtime,
  timeout,
  result,
}: RuntimeAttack): RuntimeAttackSnapshot => ({ runtime, timeout, result });

// The diagnostics of the releases before the runtime attack lack the fields.
const makeSnapshotRuntimeAttacks = (
  runtimeAttack: RuntimeAttack | null | undefined,
  refutedAttacks: RefutedAttack[] | undefined,
): {
  runtimeAttack?: RuntimeAttackSnapshot;
  refutedAttacks?: RefutedAttackSnapshot[];
} => ({
  ...(runtimeAttack === null || runtimeAttack === undefined
    ? {}
    : { runtimeAttack: makeSnapshotRuntimeAttack(runtimeAttack) }),
  ...(refutedAttacks === undefined || refutedAttacks.length === 0
    ? {}
    : {
        refutedAttacks: refutedAttacks.map(
          ({ complexity, attack, runtimeAttack }) => ({
            complexity: complexity.summary,
            attackPattern: attack.pattern,
            runtimeAttack: makeSnapshotRuntimeAttack(runtimeAttack),
          }),
        ),
      }),
});

const makeSnapshotDiagnostics = (
  input: string,
  result: Diagnostics | InvalidInput,
): DiagnosticsSnapshot => {
  switch (result.status) {
    case "invalid":
      return { status: "invalid", input };
    case "safe":
      return {
        status: "safe",
        source: result.source,
        flags: result.flags,
        checker: result.checker,
        ...makeSnapshotUpperBound(result.upperBound),
        ...makeSnapshotRuntimeAttacks(null, result.refutedAttacks),
      };
    case "vulnerable":
      return {
        status: "vulnerable",
        source: result.source,
        flags: result.flags,
        checker: result.checker,
        complexity: {
          type: result.complexity.type,
          summary: result.complexity.summary,
        },
        attackPattern: result.attack.pattern,
        hotspot: makeSnapshotHotspot(result.hotspot),
        ...makeSnapshotUpperBound(result.upperBound),
        ...makeSnapshotRuntimeAttacks(
          result.runtimeAttack,
          result.refutedAttacks,
        ),
      };
    case "unknown":
      return {
        status: "unknown",
        source: result.source,
        flags: result.flags,
        checker: result.checker,
        error:
          "message" in result.error
            ? { kind: result.error.kind, message: result.error.message }
            : { kind: result.error.kind },
        ...makeSnapshotUpperBound(result.upperBound),
        ...makeSnapshotRuntimeAttacks(null, result.refutedAttacks),
      };
  }
};

export const makeSnapshot = ({
  build,
  input,
  params,
  result,
  time,
  date,
}: {
  build: Build;
  input: string;
  params: CheckParams;
  result: Diagnostics | InvalidInput;
  time: number;
  date: string;
}): Snapshot => ({
  v: 1,
  build,
  input,
  params,
  result: makeSnapshotDiagnostics(input, result),
  time,
  date,
});

/** Whether the snapshot was recorded for the given input and the parameters of the build.
 *
 * A parameter that the snapshot lacks, because its build was older, counts as recorded with the default of the build.
 */
export const sameRequest = (
  snapshot: Snapshot,
  input: string,
  params: CheckParams,
  build: Build,
): boolean => {
  const recorded: Record<string, unknown> = snapshot.params;
  const defaults: Record<string, unknown> = parseParams({}, build);
  return (
    snapshot.input === input &&
    Object.keys(recorded).every((name) => name in params) &&
    Object.entries(params).every(
      ([name, value]) =>
        JSON.stringify(name in recorded ? recorded[name] : defaults[name]) ===
        JSON.stringify(value),
    )
  );
};

export const summarize = (result: DiagnosticsSnapshot): string =>
  result.status === "vulnerable"
    ? `${result.status} (${result.complexity.summary})`
    : result.status;

const describeRuntimeAttackResult = (
  result: RuntimeAttackSnapshot["result"],
): string => {
  switch (result.kind) {
    case "finish":
      return `finished in ${result.time} ms`;
    case "timeout":
      return "timed out";
    case "engine-limit":
      return `engine limit: ${result.message}`;
    case "engine-error":
      return `engine error: ${result.message}`;
  }
};

/** Whether the engine confirms the attack, that is, the attack is effective on it. */
export const isConfirmed = ({ result }: RuntimeAttackSnapshot): boolean =>
  result.kind === "timeout" || result.kind === "engine-limit";

/** Describes the runtime attack as the CLI does, e.g. `confirmed (timed out on chrome 142.0.0.0, timeout: 100 ms)`. */
export const describeRuntimeAttack = (
  runtimeAttack: RuntimeAttackSnapshot,
): string => {
  const { runtime, timeout, result } = runtimeAttack;
  const limit = timeout === null ? "none" : `${timeout} ms`;
  return `${isConfirmed(runtimeAttack) ? "confirmed" : "refuted"} (${describeRuntimeAttackResult(result)} on ${runtime}, timeout: ${limit})`;
};

export const encode = (snapshot: Snapshot): string =>
  PREFIX + compressToEncodedURIComponent(JSON.stringify(snapshot));

export const decode = (hash: string): Snapshot | null => {
  const body = hash.replace(/^#/, "");
  if (!body.startsWith(PREFIX)) return null;
  try {
    const snapshot = JSON.parse(
      decompressFromEncodedURIComponent(body.slice(PREFIX.length)) ?? "",
    );
    return snapshot?.v === 1 ? (snapshot as Snapshot) : null;
  } catch {
    return null;
  }
};

/** Returns the hotspot of the snapshot, or of its upper bound, with the temperatures of `Diagnostics`. */
export const hotspotOf = (snapshot: { hotspot: HotspotSnapshot }): Hotspot[] =>
  snapshot.hotspot.map(({ start, end, temperature }) => ({
    start,
    end,
    temperature: ({ heat: "hot", normal: "warm", cold: "cold" } as const)[
      temperature
    ],
  }));
