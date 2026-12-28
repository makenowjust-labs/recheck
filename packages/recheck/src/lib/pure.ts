// @ts-expect-error
import * as bundle from "../../../../target/recheck-js-opt/recheck.js";

import { decodeDiagnostics } from "./codec";

import type { Diagnostics, Parameters } from "../..";
import type { Runner } from "./runner";

/**
 * The well-typed shortcut to Scala.js (pure JavaScript) implementation.
 *
 * The runner runs the runtime attacks, which do not run without it.
 */
export function check(
  source: string,
  flags: string,
  params: Parameters = {},
  runner?: Runner,
): Diagnostics {
  return decodeDiagnostics(bundle.check(source, flags, params, runner));
}
