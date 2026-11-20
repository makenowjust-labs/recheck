import { Runtime } from "./runtime";
import { RuntimeBuffer } from "./runtime-buffer";

import type { Request } from "./runtime";

let runtime: Runtime | null = null;

// The first message has the memory of the buffer, and the others are the requests.
self.addEventListener(
  "message",
  ({
    data,
  }: MessageEvent<Request | { type: "start"; memory: SharedArrayBuffer }>) => {
    if (data.type === "start") {
      runtime = new Runtime(new RuntimeBuffer(data.memory));
      self.postMessage("ready");
    } else {
      runtime!.handle(data);
    }
  },
);

// The below two lines are dummy to pass a type checking.
declare function createRuntimeWorker(): Worker;
export { createRuntimeWorker as default };
