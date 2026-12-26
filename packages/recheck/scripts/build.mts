import { build as esbuild } from "esbuild";

import type {
  BuildOptions,
  Plugin,
  PluginBuild,
  OnLoadArgs,
  OnResolveArgs,
} from "esbuild";

const isProduction = process.env["NODE_ENV"] === "production";

// The packages that are bundled: the private `recheck-parameters` is not published, and the runtime worker runs as a
// script without its dependencies.
const bundledPackages = ["recheck-parameters", "@bjorn3/browser_wasi_shim"];

// See https://github.com/evanw/esbuild/issues/619#issuecomment-751995294.
const makeAllPackagesExternalPlugin: Plugin = {
  name: "make-all-packages-external",
  setup(build: PluginBuild) {
    // Must not start with "/" or "./" or "../" or a drive letter like "D:\"
    const filter = /^[^./](?:[^:]|$)|^\.[^./]|^\.\.[^/]/;
    build.onResolve({ filter }, (args: OnResolveArgs) =>
      bundledPackages.includes(args.path)
        ? undefined
        : { path: args.path, external: true },
    );
  },
};

/**
 * Returns a plugin that loads a module matching the filter as a function creating a worker of its bundle.
 *
 * `inject` returns the files injected into the bundle for the platform, and `plugins` are the ones of its build.
 */
const inlineWorkerPlugin = (
  filter: RegExp,
  inject: (platform: BuildOptions["platform"]) => string[],
  plugins: Plugin[],
): Plugin => ({
  name: "inline-worker",
  setup(build: PluginBuild) {
    const { plugins: _, ...initialOptions } = build.initialOptions;
    build.onLoad({ filter }, async (args: OnLoadArgs) => {
      const result = await esbuild({
        ...initialOptions,
        entryPoints: [args.path],
        inject: inject(initialOptions.platform),
        format: "iife",
        target: "es2020",
        write: false,
        plugins: [makeAllPackagesExternalPlugin, ...plugins],
        sourcemap: isProduction ? false : "inline",
      });
      const workerCode = result.outputFiles![0].text;

      let contents = "";
      contents += `const script = ${JSON.stringify(workerCode)};\n`;
      contents += "\n";
      contents += "export default function createInlineWorker() {\n";
      contents +=
        '  const blob = new Blob([script], { type: "text/javascript" });\n';
      contents += "  const url = URL.createObjectURL(blob);\n";
      contents += "  const worker = new Worker(url);\n";
      contents += "  URL.revokeObjectURL(url);\n";
      contents += "  return worker;\n";
      contents += "}\n";

      return {
        contents,
        loader: "js",
      };
    });
  },
});

const runtimeWorkerPlugin = inlineWorkerPlugin(
  /[/\\]runtime-worker\.ts$/,
  () => [],
  [],
);

// The worker of the browser has the runtime worker in its bundle.
const workerPlugin = inlineWorkerPlugin(
  /[/\\]worker\.(?:js|ts)$/,
  (platform) => [`src/inject/worker-${platform}.ts`],
  [runtimeWorkerPlugin],
);

const formats = [
  { format: "cjs", extension: "js" },
  { format: "esm", extension: "mjs" },
] as const;

const main = async () => {
  for (const { format, extension } of formats) {
    await esbuild({
      entryPoints: ["src/main.ts"],
      inject: ["src/inject/main.ts"],
      bundle: true,
      minify: isProduction,
      format,
      target: "es2020",
      logLevel: "error",
      platform: "node",
      plugins: [makeAllPackagesExternalPlugin, workerPlugin],
      outfile: `lib/main.${extension}`,
    });
    await esbuild({
      entryPoints: ["src/browser.ts"],
      bundle: true,
      minify: isProduction,
      format,
      target: "es2020",
      logLevel: "error",
      platform: "browser",
      plugins: [makeAllPackagesExternalPlugin, workerPlugin],
      outfile: `lib/browser.${extension}`,
    });
  }
  await esbuild({
    entryPoints: ["src/synckit-worker.ts"],
    bundle: false,
    minify: isProduction,
    format: "cjs",
    target: "es2020",
    logLevel: "error",
    platform: "node",
    plugins: [makeAllPackagesExternalPlugin],
    outfile: "lib/synckit-worker.js",
  });
};

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
