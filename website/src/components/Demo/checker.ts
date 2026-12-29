import * as bundled from "recheck/lib/browser";

import { importModule } from "./importModule";

import type { Build } from "./builds";

// The releases before 5.0.0 have no `repair`.
export type Checker = Pick<typeof bundled, "check"> &
  Partial<Pick<typeof bundled, "repair">>;

export const messageOf = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

const moduleUrl = (version: string): string =>
  `https://cdn.jsdelivr.net/npm/recheck@${version}/lib/browser.mjs`;

const loading = new Map<string, Promise<Checker>>();

/** Resolves the `recheck` module for the build, fetching releases from the CDN once. */
const load = (build: Build): Promise<Checker> => {
  if (build.type !== "release") return Promise.resolve(bundled);
  let promise = loading.get(build.version);
  if (promise === undefined) {
    promise = importModule(moduleUrl(build.version)) as Promise<Checker>;
    loading.set(build.version, promise);
    promise.catch(() => loading.delete(build.version));
  }
  return promise;
};

const aborted = (signal: AbortSignal): Promise<null> =>
  new Promise((resolve) => {
    if (signal.aborted) resolve(null);
    signal.addEventListener("abort", () => resolve(null), { once: true });
  });

/** Resolves the `recheck` module for the build, or `null` when the signal is aborted before it is loaded. */
export const loadChecker = (
  build: Build,
  signal: AbortSignal,
): Promise<Checker | null> => Promise.race([aborted(signal), load(build)]);
