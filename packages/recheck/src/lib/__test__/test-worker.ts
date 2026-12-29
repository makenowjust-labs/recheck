import { readFileSync } from "node:fs";

import * as inject from "../../inject/main";

const script = readFileSync(
  new URL("test-worker-script.js", import.meta.url),
  "utf-8",
);

/** Creates a worker as the bundle does (see `scripts/build.mts`). */
export default function createWorker(): Worker {
  const url = inject.URL.createObjectURL(inject.Blob(script));
  const worker = inject.Worker(url);
  inject.URL.revokeObjectURL(url);
  return worker;
}
