import path from "node:path";

import { expect, test as base } from "@playwright/test";

import { dialectsOf, parseParams } from "../src/components/Demo/params";
import { encode } from "../src/components/Demo/permalink";

import type { Page } from "@playwright/test";
import type { Build } from "../src/components/Demo/builds";
import type { Snapshot } from "../src/components/Demo/permalink";

const CDN_MODULE = "https://cdn.jsdelivr.net/npm/recheck@*/lib/browser.mjs";
const LOCAL_MODULE = path.join(
  path.dirname(require.resolve("recheck/package.json")),
  "lib/browser.mjs",
);

const test = base.extend<{ cdn: string[]; errors: string[] }>({
  // Releases are served from the local build so that the tests do not depend on the CDN.
  cdn: [
    async ({ page }, use) => {
      const requests: string[] = [];
      await page.route(CDN_MODULE, (route) => {
        requests.push(route.request().url());
        return route.fulfill({
          path: LOCAL_MODULE,
          contentType: "text/javascript",
          headers: { "access-control-allow-origin": "*" },
        });
      });
      await use(requests);
    },
    { auto: true },
  ],
  errors: [
    async ({ page }, use) => {
      const errors: string[] = [];
      page.on("pageerror", (error) => errors.push(error.message));
      page.on("console", (message) => {
        // A blocked request is reported here too, and the tests assert on how the page handles it.
        if (
          message.type() === "error" &&
          !message.text().startsWith("Failed to load resource")
        ) {
          errors.push(message.text());
        }
      });
      await use(errors);
      expect(errors).toEqual([]);
    },
    { auto: true },
  ],
});

/** Waits for the page that the service worker isolates by a reload, and for its hydration, which resets the inputs. */
const waitForReady = async (page: Page): Promise<void> => {
  await page.waitForFunction(
    () =>
      window.crossOriginIsolated &&
      document.documentElement.dataset["hasHydrated"] === "true",
  );
};

const open = async (page: Page, hash = ""): Promise<void> => {
  await page.goto(`playground/${hash}`);
  await waitForReady(page);
};

const input = (page: Page) => page.locator('textarea[name="input"]');
const check = (page: Page) =>
  page.getByRole("button", { name: "Check" }).click();
const resultTitles = (page: Page) =>
  page.locator(".card__header h3", { hasText: "Result" });
const footers = (page: Page) => page.locator(".card__footer");

test("runs the input with the chosen build and records a permalink", async ({
  page,
  cdn,
}) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const labels = await version.locator("option").allTextContents();
  const release = labels[0]!;
  const bundled = labels.at(-1)!;
  expect(release).toMatch(/^v\d/);

  await input(page).fill("/^(a|a)*$/");
  await check(page);
  await expect(page.locator(".badge", { hasText: "vulnerable" })).toBeVisible();
  await expect(footers(page)).toContainText(`recheck ${release}`);
  expect(cdn).toHaveLength(1);
  expect(new URL(page.url()).hash).toMatch(/^#r=/);

  await version.selectOption(bundled);
  await check(page);
  await expect(footers(page)).toContainText(`recheck ${bundled}`);
  expect(cdn).toHaveLength(1);
});

test("restores a permalink and compares a new run against it", async ({
  page,
}) => {
  const build: Build = { type: "release", version: "4.5.9" };
  const recorded: Snapshot = {
    v: 1,
    build,
    input: "/a/",
    params: parseParams({ checker: "automaton" }, build),
    result: { status: "safe", source: "a", flags: "", checker: "automaton" },
    time: 1,
    date: "2026-10-25T00:00:00.000Z",
  };
  await open(page, `#${encode(recorded)}`);
  await expect(input(page)).toHaveValue("/a/");
  await expect(page.locator('select[name="checker"]')).toHaveValue("automaton");
  await expect(page.locator(".card__header .badge")).toHaveText("recorded");
  await expect(footers(page)).toContainText("recheck v4.5.9");
  await expect(page.locator(".alert--warning")).toContainText(
    "recorded with recheck v4.5.9",
  );

  await check(page);
  await expect(page.locator(".alert--success")).toHaveText(
    "The result matches the recorded one.",
  );
  await expect(resultTitles(page)).toHaveCount(2);

  await input(page).fill("/b/");
  await check(page);
  await expect(resultTitles(page)).toHaveCount(1);
  await expect(page.locator(".card__header .badge")).toHaveCount(0);
});

test("reports a release that cannot be loaded", async ({ page }) => {
  await page.route(CDN_MODULE, (route) => route.abort());
  await open(page);
  await check(page);
  await expect(page.locator(".alert--danger")).toContainText(
    /^Failed to load recheck v/,
  );
  await expect(resultTitles(page)).toHaveCount(0);
});

test("reports a check that fails", async ({ page }) => {
  await page.route(CDN_MODULE, (route) =>
    route.fulfill({
      body: 'export const check = async () => { throw new Error("broken"); };',
      contentType: "text/javascript",
      headers: { "access-control-allow-origin": "*" },
    }),
  );
  await open(page);
  await check(page);
  await expect(page.locator(".alert--danger")).toContainText(
    /^Failed to check with recheck v.*: broken$/,
  );
  await expect(resultTitles(page)).toHaveCount(0);
  await expect(page.getByRole("button", { name: "Check" })).toBeEnabled();
});

test("offers the dialects of the selected build", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const labels = await version.locator("option").allTextContents();
  const dialect = page.locator('select[name="dialect"]');

  await version.selectOption(labels.at(-1)!);
  await dialect.selectOption("icu");
  await expect(dialect).toHaveValue("icu");

  // A release without a dialect neither offers it nor keeps it selected.
  for (const label of labels.slice(0, -1)) {
    const build: Build = { type: "release", version: label.slice(1) };
    await version.selectOption(label);
    const expected = dialectsOf(build);
    if (expected.length === 1) {
      await expect(dialect).toHaveCount(0);
      continue;
    }
    await expect(dialect.locator("option")).toHaveCount(expected.length);
    expect(
      await dialect
        .locator("option")
        .evaluateAll((options) =>
          options.map((option) => (option as HTMLOptionElement).value),
        ),
    ).toEqual(expected);
    if (!expected.includes("icu")) {
      await expect(dialect).toHaveValue("javascript");
    }
  }
});

test("runs the attacks on the engine of the browser", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const labels = await version.locator("option").allTextContents();
  const parameter = (name: string) => page.locator(`input[name="${name}"]`);
  await page.getByText("Parameters", { exact: true }).click();
  await page.locator('select[name="runtimeAttack"]').selectOption("true");
  await parameter("runtimeAttackTimeout").fill("300");

  // The Playground tells that a release before the runtime attacks of the browser does not run them.
  // Only prereleases of 5.0.0 are such releases with the parameter, which the list drops after 5.0.0.
  const unsupported = "v5.0.0-beta.2";
  if (labels.includes(unsupported)) {
    await version.selectOption(unsupported);
    await check(page);
    await expect(
      page.locator(".badge", { hasText: "vulnerable" }),
    ).toBeVisible();
    await expect(
      page.getByText(
        `recheck ${unsupported} does not run the runtime-attack verification in the browser.`,
      ),
    ).toBeVisible();
  }

  await version.selectOption(labels.at(-1)!);
  await check(page);
  await expect(
    page.getByText(
      /^confirmed \(timed out on chrome [\d.]+, timeout: 300 ms\)$/,
    ),
  ).toBeVisible();
  await expect(page.getByRole("alert")).toHaveCount(0);

  // A short attack string finishes in time, so the attack is refuted.
  await parameter("runtimeAttackLimit").fill("100");
  await input(page).fill("/^a*a*$/");
  await check(page);
  await expect(page.locator(".badge", { hasText: "safe" })).toBeVisible();
  await expect(
    page.getByText(
      /^refuted \(finished in \d+ ms on chrome [\d.]+, timeout: 300 ms\)$/,
    ),
  ).toBeVisible();

  // The permalink records the refuted attack.
  await page.reload();
  await waitForReady(page);
  await expect(
    page.getByText(
      /^refuted \(finished in \d+ ms on chrome [\d.]+, timeout: 300 ms\)$/,
    ),
  ).toBeVisible();
});

test("runs the attacks on the WASI runtimes of the site", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  await page.getByText("Parameters", { exact: true }).click();
  await page.locator('select[name="runtimeAttack"]').selectOption("true");
  await page.locator('input[name="runtimeAttackTimeout"]').fill("300");
  const run = async (dialect: string, pattern: string, expected: RegExp) => {
    await page.locator('select[name="dialect"]').selectOption(dialect);
    await input(page).fill(pattern);
    await check(page);
    await expect(page.getByText(expected)).toBeVisible();
  };

  // Ruby matches the first attack fast by its memoization, which a back-reference turns off.
  await run(
    "ruby",
    "/^(a|a)*$/",
    /^refuted \(finished in \d+ ms on ruby [\d.]+ \(wasm32-wasi\), timeout: 300 ms\)$/,
  );
  await run(
    "ruby",
    "/^(a|a)*\\1$/",
    /^confirmed \(timed out on ruby [\d.]+ \(wasm32-wasi\), timeout: 300 ms\)$/,
  );
  await run(
    "python",
    "/^(a|a)*$/",
    /^confirmed \(timed out on python [\d.]+ \(wasm32-wasi\), timeout: 300 ms\)$/,
  );
  await run(
    "python-regex",
    "/^(a|a)*\\1$/",
    /^confirmed \(timed out on python-regex [\d.]+ \(python [\d.]+, wasm32-wasi\), timeout: 300 ms\)$/,
  );
});

test("shows the parameters of the selected dialect", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  const select = (name: string) => page.locator(`select[name="${name}"]`);
  const options = (name: string) =>
    select(name).locator("option").allTextContents();
  // The dialect is chosen outside the parameters, and its settings are in them.
  await expect(select("dialect")).toBeVisible();
  await expect(page.locator('details select[name="dialect"]')).toHaveCount(0);
  await page.getByText("Parameters", { exact: true }).click();
  await expect(select("dialect")).toHaveValue("javascript");
  await expect(select("dialectType")).toHaveCount(0);
  await expect(select("dialectSource")).toHaveCount(0);

  await expect(
    page.getByRole("link", { name: "Details of javascript" }),
  ).toHaveAttribute("href", "/recheck/docs/usage/dialects/javascript/");

  await expect(
    page.getByRole("link", { name: "Details of javascript" }),
  ).toHaveAttribute("target", "_blank");

  await select("dialect").selectOption("perl");
  await expect(
    page.getByRole("link", { name: "Details of perl" }),
  ).toHaveAttribute("href", "/recheck/docs/usage/dialects/perl/");
  expect(await options("dialectUtf8")).toEqual(["true", "false"]);
  await expect(select("dialectSource")).toHaveValue("literal");
  await expect(select("dialectEncoding")).toHaveCount(0);

  await select("dialect").selectOption("ruby");
  expect(await options("dialectEncoding")).toEqual(["UTF-8", "ASCII-8BIT"]);
  await select("dialect").selectOption("python");
  expect(await options("dialectType")).toEqual(["str", "bytes"]);
  await expect(select("dialectType")).toHaveValue("str");
  await expect(select("dialectUtf8")).toHaveCount(0);

  await select("dialect").selectOption("perl");
  await select("dialectUtf8").selectOption("false");
  await input(page).fill("/^(?:é|é)*$/");
  await check(page);
  await expect(page.locator(".badge", { hasText: "vulnerable" })).toBeVisible();

  // The permalink restores the parameters of the dialect.
  await page.reload();
  await waitForReady(page);
  await expect(select("dialect")).toHaveValue("perl");
  await expect(select("dialectUtf8")).toHaveValue("false");
  await expect(select("dialectSource")).toHaveValue("literal");
});
