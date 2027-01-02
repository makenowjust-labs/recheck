import {
  compressToEncodedURIComponent,
  decompressFromEncodedURIComponent,
} from "lz-string";

import { compose } from "./edits";
import { parseParams } from "./params";

import type {
  Change,
  Diagnostics,
  Hotspot,
  Match,
  RefutedAttack,
  RuntimeAttack,
  Rx,
  UnitMode,
  UpperBound,
  Usage,
  Warning,
} from "recheck";
import type { Build } from "./builds";
import type { Mode, PlaygroundParams } from "./params";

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

export type WarningSnapshot = { kind: string; message: string };

// Only what the result card shows is recorded.
// It keeps the permalink format apart from changes of `Diagnostics` and leaves out the expanded attack string.
// The permalinks of the results without a runtime attack lack `runtimeAttack` and `refutedAttacks`.
// The permalinks of the results without a warning lack `warnings`.
export type DiagnosticsSnapshot =
  | { status: "invalid"; input: string }
  | {
      status: "safe";
      source: string;
      flags: string;
      checker: Checker;
      upperBound?: UpperBoundSnapshot;
      refutedAttacks?: RefutedAttackSnapshot[];
      warnings?: WarningSnapshot[];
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
      warnings?: WarningSnapshot[];
    }
  | {
      status: "unknown";
      source: string;
      flags: string;
      checker?: Checker;
      error: { kind: string; message?: string };
      upperBound?: UpperBoundSnapshot;
      refutedAttacks?: RefutedAttackSnapshot[];
      warnings?: WarningSnapshot[];
    };

export type Keep =
  "all" | "named" | "match-range" | "match" | (number | string)[];

// Only what the result card of the repair shows is recorded, as for `DiagnosticsSnapshot`.
// `changes` are the ones of all the edits together, which the permalinks recorded before the edits lack.
export type RxSnapshot =
  | { status: "invalid" }
  | { status: "safe" }
  | {
      status: "repaired";
      repaired: string;
      changes?: Change[];
      complexity: { type: string; summary: string };
      unitMode?: UnitMode;
      usage?: Usage;
      requested?: number[];
      kept: number[];
      comparison:
        | { kind: "same" }
        | { kind: "unknown" }
        | {
            kind: "different";
            input: string | number[];
            original: Match | null;
            repaired: Match | null;
          };
      isTimeout: boolean;
    }
  | { status: "unknown"; error: { kind: string; message?: string } | null };

/** A result and everything needed to reproduce it, as stored in a permalink. */
export type Snapshot = {
  v: 1;
  build: Build;
  input: string;
  params: PlaygroundParams;
  result: DiagnosticsSnapshot;
  time: number;
  date: string;
};

/** A repair and everything needed to reproduce it, as stored in a permalink of the repair page. */
export type RepairSnapshot = {
  v: 1;
  build: Build;
  input: string;
  params: PlaygroundParams;
  keep: Keep;
  result: RxSnapshot;
  time: number;
  date: string;
};

/** The input that a page passes to another one, which does not run by itself. */
export type InputSnapshot = {
  v: 1;
  /** The build to choose, or the default one without it. */
  build?: Build;
  input: string;
  /** The parameters, or the default ones without them. */
  params?: PlaygroundParams;
};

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

// The diagnostics of the releases before the warnings lack the field.
const makeSnapshotWarnings = (
  warnings: Warning[] | undefined,
): { warnings?: WarningSnapshot[] } =>
  warnings === undefined || warnings.length === 0
    ? {}
    : { warnings: warnings.map(({ kind, message }) => ({ kind, message })) };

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
        ...makeSnapshotWarnings(result.warnings),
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
        ...makeSnapshotWarnings(result.warnings),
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
        ...makeSnapshotWarnings(result.warnings),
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
  params: PlaygroundParams;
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

const makeSnapshotRx = (result: Rx | InvalidInput): RxSnapshot => {
  switch (result.status) {
    case "invalid":
    case "safe":
      return { status: result.status };
    case "repaired": {
      const { requested, kept, ...comparison } = result.comparison;
      return {
        status: "repaired",
        repaired: result.repaired,
        changes: compose(result.source, result.edits),
        complexity: {
          type: result.complexity.type,
          summary: result.complexity.summary,
        },
        unitMode: result.unitMode,
        usage: result.usage,
        requested,
        kept,
        comparison,
        isTimeout: result.isTimeout,
      };
    }
    case "unknown":
      return {
        status: "unknown",
        error:
          result.error === null
            ? null
            : "message" in result.error
              ? { kind: result.error.kind, message: result.error.message }
              : { kind: result.error.kind },
      };
  }
};

export const makeRepairSnapshot = ({
  result,
  ...request
}: Omit<RepairSnapshot, "v" | "result"> & {
  result: Rx | InvalidInput;
}): RepairSnapshot => ({ v: 1, ...request, result: makeSnapshotRx(result) });

/** Whether the snapshot was recorded for the given input and the parameters of the build.
 *
 * A parameter that the snapshot lacks, because its build was older, counts as recorded with the default of the build.
 */
export const sameRequest = (
  snapshot: { input: string; params: object },
  input: string,
  params: object,
  build: Build,
  mode: Mode = "check",
): boolean => {
  const recorded = snapshot.params as Record<string, unknown>;
  const defaults: Record<string, unknown> = parseParams({}, build, mode);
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

type ComparisonSnapshot = Extract<
  RxSnapshot,
  { status: "repaired" }
>["comparison"];

const sameComparison = (
  a: ComparisonSnapshot,
  b: ComparisonSnapshot,
): boolean => {
  if (a.kind !== "different" || b.kind !== "different") {
    return a.kind === b.kind;
  }
  return (["input", "original", "repaired"] as const).every(
    (name) => JSON.stringify(a[name]) === JSON.stringify(b[name]),
  );
};

/** Returns the names of the rows of the result card that differ between the repairs. */
export const differencesOfRepairs = (
  recorded: RxSnapshot,
  current: RxSnapshot,
): string[] => {
  if (recorded.status === "repaired" && current.status === "repaired") {
    return [
      ...(recorded.isTimeout === current.isTimeout ? [] : ["Status"]),
      ...(recorded.repaired === current.repaired ? [] : ["Repaired"]),
      ...(recorded.complexity.summary === current.complexity.summary
        ? []
        : ["Complexity"]),
      ...(recorded.kept.join() === current.kept.join() &&
      sameComparison(recorded.comparison, current.comparison)
        ? []
        : ["Comparison"]),
    ];
  }
  if (recorded.status === "unknown" && current.status === "unknown") {
    return [
      ...(recorded.error?.kind === current.error?.kind ? [] : ["Error Kind"]),
      ...(recorded.error?.message === current.error?.message
        ? []
        : ["Error Message"]),
    ];
  }
  return recorded.status === current.status ? [] : ["Status"];
};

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

/** The snapshots that a hash stores, by the kinds. */
export type Snapshots = {
  check: Snapshot;
  repair: RepairSnapshot;
  input: InputSnapshot;
};

const PREFIXES: Record<keyof Snapshots, string> = {
  check: "r=",
  repair: "repair=",
  input: "input=",
};

export const encode = <K extends keyof Snapshots = "check">(
  snapshot: Snapshots[K],
  kind: K = "check" as K,
): string =>
  PREFIXES[kind] + compressToEncodedURIComponent(JSON.stringify(snapshot));

export const decode = <K extends keyof Snapshots = "check">(
  hash: string,
  kind: K = "check" as K,
): Snapshots[K] | null => {
  const prefix = PREFIXES[kind];
  const body = hash.replace(/^#/, "");
  if (!body.startsWith(prefix)) return null;
  try {
    const snapshot = JSON.parse(
      decompressFromEncodedURIComponent(body.slice(prefix.length)) ?? "",
    );
    return snapshot?.v === 1 ? (snapshot as Snapshots[K]) : null;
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
