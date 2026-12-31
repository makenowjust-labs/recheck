import type { Diagnostics, Rx } from "../..";

/** Returns the string of the JSON, which is an array of UTF-16 code units when it has a lone surrogate. */
export function decodeString(json: string | number[]): string {
  return Array.isArray(json)
    ? json.map((unit) => String.fromCharCode(unit)).join("")
    : json;
}

/** Returns the diagnostics of the JSON. */
export function decodeDiagnostics(json: any): Diagnostics {
  return decodeResult(json);
}

/** Returns the result of a repair of the JSON. */
export function decodeRx(json: any): Rx {
  const rx = decodeResult(json);
  if (json.status === "repaired") {
    rx.repaired = decodeString(json.repaired);
    rx.edits = json.edits.map(({ changes }: any) => ({
      changes: changes.map((change: any) => ({
        ...change,
        text: decodeString(change.text),
      })),
    }));
  }
  return rx;
}

/** Returns the result of the JSON with the strings that every result has. */
function decodeResult(json: any): any {
  const result = {
    ...json,
    source: decodeString(json.source),
    flags: decodeString(json.flags),
  };
  if (json.error?.message !== undefined) {
    result.error = {
      ...json.error,
      message: decodeString(json.error.message),
    };
  }
  return result;
}
