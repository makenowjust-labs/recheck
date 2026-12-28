import type { Dialect, Parameters } from "./parameters";

/**
 * Checks whether the given RegExp pattern is ReDoS vulnerable or safe.
 * It takes an optional argument to specify parameters.
 */
export function check(
  source: string,
  flags: string,
  params?: Parameters & HasAbortSignal,
): Promise<Diagnostics>;

/**
 * Synchronous version of `check`. Take care that it will block the Node.js process.
 */
export function checkSync(
  source: string,
  flags: string,
  params?: Parameters,
): Diagnostics;

export type {
  BoostRegexUsage,
  Dialect,
  DialectParameter,
  DialectSettings,
  DotNetUsage,
  ICUUsage,
  JavaScriptUsage,
  JavaUsage,
  PCREUsage,
  Parameters,
  PerlUsage,
  PythonUsage,
  RubyUsage,
} from "./parameters";

/**
 * HasAbortSignal is a mix-in type for having `signal` field.
 */
export type HasAbortSignal = {
  /**
   * Signal to abort the check.
   */
  signal?: AbortSignal;
};

/**
 * Diagnostics is what `check` reports about a RegExp: the evidence for judging its ReDoS risk, not a final verdict.
 * It takes one of the following three statuses:
 *
 * - `safe`: The checking found no attack string within its limits.
 * - `vulnerable`: The checking found an attack string.
 * - `unknown`: The checking could not finish because of an error, so it gives no evidence either way.
 */
export type Diagnostics =
  SafeDiagnostics | VulnerableDiagnostics | UnknownDiagnostics;

/**
 * SafeDiagnostics is the type of the diagnostics in which the checking found no attack string.
 */
export type SafeDiagnostics = {
  source: string;
  flags: string;
  dialect: Dialect;
  unitMode: UnitMode;
  usage: Usage;
  status: "safe";
  complexity: SafeComplexity;
  upperBound: UpperBound | null;
  refutedAttacks: RefutedAttack[];
  checker: "automaton" | "fuzz";
};

/**
 * VulnerableDiagnostics is the type of the diagnostics with the attack string that the checking found.
 */
export type VulnerableDiagnostics = {
  source: string;
  flags: string;
  dialect: Dialect;
  unitMode: UnitMode;
  usage: Usage;
  status: "vulnerable";
  complexity: VulnerableComplexity;
  attack: AttackPattern;
  hotspot: Hotspot[];
  /**
   * The run of the attack string on the real regex engine, or `null` if it is not run.
   */
  runtimeAttack: RuntimeAttack | null;
  upperBound: UpperBound | null;
  refutedAttacks: RefutedAttack[];
  checker: "automaton" | "fuzz";
};

/**
 * UpperBound is the upper bound of the matching time complexity that the fuzz checker finds before fuzzing.
 *
 * The diagnostics have it when the fuzz checker runs and finds the bound, and `null` otherwise.
 * If the bound is linear, the regex is safe without fuzzing.
 */
export type UpperBound = {
  /**
   * The complexity of the bound, which is `linear` or vulnerable, and whose `isFuzz` is `false`.
   */
  complexity:
    { type: "linear"; summary: string; isFuzz: false } | VulnerableComplexity;
  /**
   * The hotspot of the worst attack string of the bound, which is empty if the bound is linear.
   * The bound may count matchings that the regex engine does not take, so it may not be an actual hotspot.
   */
  hotspot: Hotspot[];
};

/**
 * UnitMode is the unit of the attack strings.
 *
 * - `utf16`: UTF-16 code units.
 * - `utf16-code-point`: code points read from UTF-16, where a lone surrogate is a code point, but a high surrogate followed by a low surrogate is one code point.
 * - `code-point`: code points, where the surrogates are ordinary code points in any order.
 * - `scalar-value`: Unicode scalar values, which are the code points other than the surrogates.
 * - `byte`: bytes.
 */
export type UnitMode =
  "utf16" | "utf16-code-point" | "code-point" | "scalar-value" | "byte";

/**
 * Usage is how a program uses the pattern, which the pattern is checked for.
 * It is the `usage` setting of the `dialect` parameter, or the usage that `auto` stands for.
 */
export type Usage =
  | "match"
  | "prefix-match"
  | "full-match"
  | "match-loop"
  | "contiguous-match-loop";

/**
 * RefutedAttack is an attack that the runtime-attack verification refuted before the result.
 */
export type RefutedAttack = {
  complexity: VulnerableComplexity;
  attack: AttackPattern;
  hotspot: Hotspot[];
  runtimeAttack: RuntimeAttack;
};

/**
 * RuntimeAttack is a run of the attack string on the real regex engine of the dialect.
 */
export type RuntimeAttack = {
  /**
   * The runtime name and version.
   */
  runtime: string;
  /**
   * The timeout of the matching in milliseconds, or `null` if it is infinite.
   */
  timeout: number | null;
  result: RuntimeAttackResult;
  /**
   * Whether the engine confirms the attack, i.e. the attack is effective there (`timeout` or `engine-limit`).
   * Otherwise, the engine refutes the attack.
   */
  isConfirmed: boolean;
};

/**
 * RuntimeAttackResult is the result of matching the attack string on the real regex engine.
 *
 * - `finish`: The matching finished in `time` milliseconds, so the attack is not effective.
 * - `timeout`: The matching did not finish in time.
 * - `engine-limit`: The engine stopped on its limit of the matching steps, e.g. PHP's backtrack limit, so the attack is effective.
 * - `engine-error`: The engine gave up with an error on the stack depth or the memory, e.g. Java's `StackOverflowError`.
 *   It may happen on a long string even if the matching takes linear time, so the attack is not considered effective.
 */
export type RuntimeAttackResult =
  | { kind: "finish"; time: number }
  | { kind: "timeout" }
  | { kind: "engine-limit"; message: string }
  | { kind: "engine-error"; message: string };

/**
 * UnknownDiagnostics is the type of the diagnostics of a checking that could not finish because of an error.
 */
export type UnknownDiagnostics = {
  source: string;
  flags: string;
  dialect: Dialect;
  /**
   * The unit mode of the pattern, or `null` if the error happened on parsing the pattern.
   */
  unitMode: UnitMode | null;
  /**
   * The usage that the pattern is checked for, or `null` if the error happened on parsing the pattern.
   */
  usage: Usage | null;
  status: "unknown";
  error: Error;
  upperBound: UpperBound | null;
  refutedAttacks: RefutedAttack[];
  checker?: "automaton" | "fuzz";
};

/**
 * SafeComplexity is a safe complexity.
 */
export type SafeComplexity = {
  type: "constant" | "linear" | "safe";
  summary: string;
  isFuzz: boolean;
};

/**
 * VulnerableComplexity is a vulnerable complexity.
 */
export type VulnerableComplexity = PolynomialComplexity | ExponentialComplexity;

/**
 * PolynomialComplexity is a polynomial (super-linear) complexity.
 * This complexity is vulnerable typically.
 */
export type PolynomialComplexity = {
  type: "polynomial";
  summary: string;
  degree: number;
  isFuzz: boolean;
};

/**
 * ExponentialComplexity is an exponential complexity.
 * This complexity is vulnerable very.
 */
export type ExponentialComplexity = {
  type: "exponential";
  summary: string;
  isFuzz: boolean;
};

/**
 * Hotspot is a hotspot of the RegExp pattern.
 */
export type Hotspot = {
  start: number;
  end: number;
  temperature: "hot" | "warm" | "cold";
};

/**
 * Error is a possible error on analyzing.
 */
export type Error =
  Timeout | Cancel | Unsupported | Invalid | RuntimeAttacksRefuted | Unexpected;

/**
 * Timeout is a timeout error.
 */
export type Timeout = { kind: "timeout" };

/** Cancel is a cancel error. */
export type Cancel = { kind: "cancel" };

/**
 * Unsupported is an error reported when the RegExp is not supported.
 */
export type Unsupported = {
  kind: "unsupported";
  message: string;
};

/**
 * Invalid is an error reported when the RegExp is invalid.
 */
export type Invalid = {
  kind: "invalid";
  message: string;
};
/**
 * RuntimeAttacksRefuted is an error reported when the runtime-attack verification refutes `maxRefutedAttacks` attacks.
 */
export type RuntimeAttacksRefuted = { kind: "runtime-attacks-refuted" };

/**
 * Unexpected is an error reported when unexpected error occurs.
 */
export type Unexpected = {
  kind: "unexpected";
  message: string;
};

/**
 * AttackPattern is an attack pattern string.
 *
 * The strings are UTF-16 code units, or bytes as the characters of the same codes if `unitMode` is `byte`.
 * A string is the array of the units of `unitMode` instead when they have a surrogate code point in
 * `utf16-code-point`, `code-point` or `scalar-value`, a lone surrogate in `utf16`, or a byte above `0x7F` in `byte`.
 */
export type AttackPattern = {
  pumps: {
    prefix: string | number[];
    pump: string | number[];
    bias: number;
  }[];
  suffix: string | number[];
  base: number;
  /**
   * The attack string, i.e. `prefix + pump.repeat(base + bias) + ... + suffix`.
   */
  string: string | number[];
  /**
   * An expression evaluating to the attack string in the host language of the dialect.
   *
   * - `javascript`: `'a'.repeat(31) + 'あ'`
   * - `python`: `'a' * 31 + 'あ'`, or `b'a' * 31 + b'!'` for `bytes`
   * - `python-regex`: the same as `python`
   * - `ruby`: `"a" + "a" * 31 + "あ\n\n"`, or `"a".b + "a".b * 31 + "!\n\n".b` for `ASCII-8BIT`
   * - `java`: `"a".repeat(31) + "あ"`
   * - `dotnet`: `string.Concat(Enumerable.Repeat("a", 31)) + "あ"` (C#, `System.Linq`)
   * - `perl`: `"a" x 31 . "\x{3042}"`
   * - `pcre`: `str_repeat('a', 31) . '!'` (PHP)
   * - `icu`: the same as `java`
   * - `boost-regex`: the same as `python`, where `bytes` are for `char`
   */
  pattern: string;
};
