import { readFileSync } from "node:fs";

import { Worker as createInlineWorker } from "../../inject/main";

const script = readFileSync(
  new URL("test-worker-script.js", import.meta.url),
  "utf-8",
);

export default function createWorker(): Worker {
  return createInlineWorker(script);
}
