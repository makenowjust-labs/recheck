/**
 * Returns the URLs of the WASI runtimes of the site by the names of the dialects, as `runtimeAttackCommand` takes them.
 *
 * The site has the runtimes that `runtimes.json` lists and `pnpm run download-runtimes` downloaded before the build,
 * whose paths from the base URL are in the `runtimes` custom field.
 */
export const runtimeCommandsOf = (
  customFields: Record<string, unknown>,
  baseUrl: string,
  origin: string,
): Record<string, string> => {
  const runtimes = customFields["runtimes"];
  if (typeof runtimes !== "object" || runtimes === null) return {};
  return Object.fromEntries(
    Object.entries(runtimes).map(([dialect, path]) => [
      dialect,
      new URL(`${baseUrl}${path}`, origin).href,
    ]),
  );
};
