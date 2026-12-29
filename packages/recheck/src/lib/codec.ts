import type { Diagnostics } from "../..";

/** Returns the string of the JSON, which is an array of UTF-16 code units when it has a lone surrogate. */
export function decodeString(json: string | number[]): string {
  return Array.isArray(json)
    ? json.map((unit) => String.fromCharCode(unit)).join("")
    : json;
}

/** Returns the diagnostics of the JSON. */
export function decodeDiagnostics(json: any): Diagnostics {
  const diagnostics = {
    ...json,
    source: decodeString(json.source),
    flags: decodeString(json.flags),
  };
  if (json.error?.message !== undefined) {
    diagnostics.error = {
      ...json.error,
      message: decodeString(json.error.message),
    };
  }
  return diagnostics;
}
