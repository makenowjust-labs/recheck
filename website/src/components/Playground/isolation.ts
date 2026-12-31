const RELOADED_KEY = "recheck:isolation-reloaded";

/**
 * Makes the page cross-origin isolated, which the runtime-attack verification needs, by the service worker at the URL.
 *
 * The service worker adds the headers of the isolation to the pages of the scope, so the page reloads once to be served
 * by it.
 * It gives up without reloading again when the reloaded page is not isolated.
 */
export const isolate = async (
  workerUrl: string,
  scope: string,
): Promise<void> => {
  if (window.crossOriginIsolated) {
    window.sessionStorage.removeItem(RELOADED_KEY);
    return;
  }
  if (
    !("serviceWorker" in navigator) ||
    window.sessionStorage.getItem(RELOADED_KEY) !== null
  ) {
    return;
  }
  const registration = await navigator.serviceWorker.register(workerUrl, {
    scope,
  });
  const worker =
    registration.active ?? registration.waiting ?? registration.installing;
  if (worker === null) return;
  if (worker.state !== "activated") {
    await new Promise<void>((resolve) => {
      worker.addEventListener("statechange", () => {
        if (worker.state === "activated") resolve();
      });
    });
  }
  window.sessionStorage.setItem(RELOADED_KEY, "true");
  window.location.reload();
};
