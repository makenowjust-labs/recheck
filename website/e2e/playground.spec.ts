import path from "node:path";

import { expect, test as base } from "@playwright/test";

import { dialectsOf, parseParams } from "../src/components/Playground/params";
import { encode } from "../src/components/Playground/permalink";

import type { Page } from "@playwright/test";
import type { Build } from "../src/components/Playground/builds";
import type {
  RepairSnapshot,
  Snapshot,
} from "../src/components/Playground/permalink";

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
  page.getByRole("button", { name: "Check", exact: true }).click();
const verify = (page: Page) =>
  page.getByLabel("Verify the attacks on the real engine");
const repair = (page: Page) =>
  page.getByRole("button", { name: "Repair", exact: true }).click();
const resultTitles = (page: Page) =>
  page.locator(".card__header h3", { hasText: "Result" });
const footers = (page: Page) => page.locator(".card__footer");
const permalinks = (page: Page, prefix: string) =>
  page.locator(`.card__body a[href*="#${prefix}="]`);

/** Expects the permalink of the new result and that of the recorded one, also after the latter is opened. */
const expectOwnPermalinks = async (
  page: Page,
  prefix: string,
  recordedUrl: string,
): Promise<void> => {
  const links = permalinks(page, prefix);
  const currentUrl = page.url();
  expect(currentUrl).not.toBe(recordedUrl);
  await expect(links).toHaveCount(2);
  await expect(links.nth(0)).toHaveAttribute("href", currentUrl);
  await expect(links.nth(1)).toHaveAttribute("href", recordedUrl);
  await links.nth(1).click();
  await expect(page).toHaveURL(recordedUrl);
  await expect(links.nth(0)).toHaveAttribute("href", currentUrl);
};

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

  const recordedUrl = page.url();
  await check(page);
  await expect(
    page.getByText("The result matches the recorded one."),
  ).toBeVisible();
  await expect(resultTitles(page)).toHaveCount(2);
  await expectOwnPermalinks(page, "r", recordedUrl);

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
  await page.getByText("Other parameters", { exact: true }).click();
  await verify(page).check();
  await parameter("runtimeAttackTimeout").fill("300");

  // The Playground tells that a release before the runtime attacks of the browser does not run them.
  // Only prereleases of 5.0.0 are such releases with the parameter, which the list drops after 5.0.0.
  const unsupported = "v5.0.0-beta.2";
  if (labels.includes(unsupported)) {
    await version.selectOption(unsupported);
    await expect(verify(page)).toBeDisabled();
    await expect(
      page.getByText(`recheck ${unsupported} does not run it in the browser.`),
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

test("warns of an attack that is left out", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  await verify(page).check();
  await page.getByText("Other parameters", { exact: true }).click();
  await page.locator('input[name="maxRuntimeAttackStringSize"]').fill("1");
  await input(page).fill("/^xyz(a|a)*$/");
  await check(page);
  const warning = page.locator(".card__body .alert--warning");
  await expect(warning).toContainText("attack string too long: ");
  await expect(warning.getByRole("link")).toHaveAttribute(
    "href",
    /\/docs\/diagnostics\/?#warnings$/,
  );

  // The permalink records the warning.
  await page.reload();
  await waitForReady(page);
  await expect(resultTitles(page)).toContainText("recorded");
  await expect(warning).toContainText("attack string too long: ");
});

test("runs the attacks on the WASI runtimes of the site", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  await verify(page).check();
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

  // A dialect without the runtime is checked without the runtime attack, which the Playground tells.
  await run("perl", "/^(a|a)*$/", /^The Playground has no engine for Perl\.$/);
  await expect(page.locator(".badge", { hasText: "vulnerable" })).toBeVisible();
});

test("shows the parameters of the selected dialect", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  const select = (name: string) => page.locator(`select[name="${name}"]`);
  const options = (name: string) =>
    select(name).locator("option").allTextContents();
  // The dialect and its settings are outside the other parameters.
  await expect(select("dialect")).toBeVisible();
  await expect(select("dialectUsage")).toBeVisible();
  await expect(page.locator('details select[name^="dialect"]')).toHaveCount(0);
  await expect(verify(page)).toBeEnabled();
  await expect(select("dialect")).toHaveValue("javascript");
  await expect(select("dialectType")).toHaveCount(0);
  await expect(select("dialectSource")).toHaveCount(0);

  await expect(
    page.getByRole("link", { name: "Details of javascript" }),
  ).toHaveAttribute("href", "/recheck/docs/dialects/javascript/");

  await expect(
    page.getByRole("link", { name: "Details of javascript" }),
  ).toHaveAttribute("target", "_blank");

  await select("dialect").selectOption("perl");
  await expect(
    page.getByRole("link", { name: "Details of perl" }),
  ).toHaveAttribute("href", "/recheck/docs/dialects/perl/");
  await expect(verify(page)).toBeDisabled();
  await expect(
    page.getByText("The Playground has no engine for Perl."),
  ).toBeVisible();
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

test("repairs a regular expression and records a permalink", async ({
  page,
}) => {
  const waitForHydration = () =>
    page.waitForFunction(
      () => document.documentElement.dataset["hasHydrated"] === "true",
    );
  await page.goto("playground/repair/");
  await waitForHydration();
  await expect(page.getByLabel("Timeout (ms)")).toHaveValue("30000");
  await expect(page.locator('input[name="timeout"]')).toHaveCount(0);

  await input(page).fill("/^(a|a)*$/i");
  await page.getByLabel("Keep").selectOption("match-range");
  await repair(page);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  await expect(page.locator(".badge", { hasText: "same" })).toBeVisible();
  const removed = page.locator('[class*="removed"]');
  await expect(removed).toHaveText(["(", "|a)"]);
  expect(new URL(page.url()).hash).toMatch(/^#repair=/);

  // The permalink restores the repair.
  await page.reload();
  await waitForHydration();
  await expect(page.locator(".card__header .badge")).toHaveText("recorded");
  await expect(input(page)).toHaveValue("/^(a|a)*$/i");
  await expect(page.getByLabel("Keep")).toHaveValue("match-range");
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  await expect(removed).toHaveText(["(", "|a)"]);

  const recordedUrl = page.url();
  await repair(page);
  await expect(
    page.getByText("The result matches the recorded one."),
  ).toBeVisible();
  await expect(resultTitles(page)).toHaveCount(2);
  await expectOwnPermalinks(page, "repair", recordedUrl);

  await page.getByLabel("Keep").selectOption("match");
  await repair(page);
  await expect(resultTitles(page)).toHaveCount(1);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
});

test("keeps the captures that the user lists", async ({ page }) => {
  await page.goto("playground/repair/");
  await page.waitForFunction(
    () => document.documentElement.dataset["hasHydrated"] === "true",
  );
  const captures = page.getByLabel("Captures (numbers or names)");
  await expect(captures).toHaveCount(0);
  await input(page).fill("/^(a|a)*(?<end>b)(c)$/");
  await page.getByLabel("Keep").selectOption("captures");
  await captures.fill("end, 3");
  await repair(page);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  await expect(
    page.getByText('["end", 3] (match + these captures)'),
  ).toBeVisible();

  // The permalink restores the captures.
  await page.reload();
  await expect(captures).toHaveValue("end, 3");
  await repair(page);
  await expect(
    page.getByText("The result matches the recorded one."),
  ).toBeVisible();

  // How the captures are written does not matter.
  await captures.fill("end,3");
  await repair(page);
  await expect(
    page.getByText("The result matches the recorded one."),
  ).toBeVisible();

  await captures.fill("missing");
  await repair(page);
  await expect(page.getByText("invalid-keep")).toBeVisible();
});

test("shows the log of the repair", async ({ page }) => {
  await page.goto("playground/repair/");
  await page.waitForFunction(
    () => document.documentElement.dataset["hasHydrated"] === "true",
  );
  const log = page.locator(".card__body pre", { hasText: "repair: round 0" });
  await input(page).fill("/^(a|a)*$/");
  await repair(page);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  await expect(log).toHaveCount(0);

  await page.getByText("Other parameters", { exact: true }).click();
  await page.locator('select[name="logger"]').selectOption("on");
  await repair(page);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  await expect(log).toBeVisible();
});

test("shows only whether it matches when the match is not kept", async ({
  page,
}) => {
  const build: Build = { type: "dev" };
  const recorded: RepairSnapshot = {
    v: 1,
    build,
    input: "/^\\{\\s*([^;]+?)\\s*\\}$/",
    params: parseParams({}, build, "repair"),
    keep: "match",
    result: {
      status: "repaired",
      repaired: "^\\{\\s*([^;\\s][^;]*)\\}$",
      complexity: { type: "linear", summary: "linear" },
      unitMode: "utf16",
      kept: [],
      comparison: {
        kind: "different",
        input: "{\t}",
        original: [],
        repaired: null,
      },
      isTimeout: false,
    },
    time: 1,
    date: "2026-10-25T00:00:00.000Z",
  };
  await page.goto(`playground/repair/#${encode(recorded, "repair")}`);
  await expect(page.locator(".card__body table td")).toHaveText([
    "Matches or not",
    "match",
    "no match",
    "Match",
    "not kept",
    "not kept",
  ]);
});

test("tells that the time ran out before the repair finished", async ({
  page,
}) => {
  const build: Build = { type: "dev" };
  const recorded: RepairSnapshot = {
    v: 1,
    build,
    input: "/^(a+)+(b+)+$/",
    params: parseParams({}, build, "repair"),
    keep: "all",
    result: {
      status: "repaired",
      repaired: "^(a+)(b+)+$",
      complexity: { type: "exponential", summary: "exponential" },
      unitMode: "utf16",
      kept: [0, 1, 2],
      comparison: { kind: "unknown" },
      isTimeout: true,
    },
    time: 30000,
    date: "2026-10-25T00:00:00.000Z",
  };
  await page.goto(`playground/repair/#${encode(recorded, "repair")}`);
  await expect(page.locator(".card__body .alert--warning")).toContainText(
    "The time ran out before the repair finished",
  );
});

test("passes the input between the check and the repair", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  await page.locator('select[name="dialect"]').selectOption("java");
  await input(page).fill("/^(a|a)*$/");
  await check(page);
  await page.getByRole("link", { name: "Repair it" }).click();

  await page.waitForURL(/\/playground\/repair\/#input=/);
  await expect(input(page)).toHaveValue("/^(a|a)*$/");
  await expect(page.locator('select[name="dialect"]')).toHaveValue("java");
  await expect(resultTitles(page)).toHaveCount(0);
  await repair(page);
  await page.getByRole("link", { name: "Check it" }).click();

  await page.waitForURL(/\/playground\/#input=/);
  await expect(input(page)).not.toHaveValue("/^(a|a)*$/");
  await expect(page.locator('select[name="dialect"]')).toHaveValue("java");
  await check(page);
  await expect(page.locator(".badge", { hasText: "safe" })).toBeVisible();
});

test("takes the input of the example on the top page", async ({ page }) => {
  await page.goto("");
  await page.getByRole("link", { name: "Open in the Playground" }).click();
  await page.waitForURL(/\/playground\/#input=/);
  await waitForReady(page);
  await expect(input(page)).toHaveValue("/^(\\w+\\s?)+$/");
  await expect(resultTitles(page)).toHaveCount(0);
  const version = page.getByLabel("recheck version");
  const labels = await version.locator("option").allTextContents();
  await expect(version).toHaveValue(labels[0]!);
  await expect(page.locator('select[name="dialect"]')).toHaveValue(
    "javascript",
  );
  await check(page);
  await expect(page.locator(".badge", { hasText: "vulnerable" })).toBeVisible();
});

test("cancels the check while the release is loaded", async ({ page, cdn }) => {
  let release = () => {};
  const released = new Promise<void>((resolve) => (release = resolve));
  await page.route(CDN_MODULE, async (route) => {
    await released;
    await route.fallback();
  });
  await open(page);
  await check(page);
  await expect(page.getByRole("status")).toBeVisible();
  await page.getByRole("button", { name: "Cancel" }).click();
  await expect(page.getByRole("status")).toHaveCount(0);

  // The canceled check does not start when the release is loaded.
  const loaded = page.waitForEvent("requestfinished", (request) =>
    request.url().includes("cdn.jsdelivr.net/npm/recheck@"),
  );
  release();
  await loaded;
  await page.waitForTimeout(500);
  await expect(resultTitles(page)).toHaveCount(0);
  expect(new URL(page.url()).hash).toBe("");

  await check(page);
  await expect(page.locator(".badge", { hasText: "vulnerable" })).toBeVisible();
  expect(cdn).toHaveLength(1);
});

test("cancels the check when the user leaves the page", async ({ page }) => {
  await open(page);
  const version = page.getByLabel("recheck version");
  const bundled = (await version.locator("option").allTextContents()).at(-1)!;
  await version.selectOption(bundled);
  await verify(page).check();
  await page.locator('input[name="runtimeAttackTimeout"]').fill("9000");
  await check(page);
  await expect(page.getByRole("status")).toBeVisible();
  await expect(verify(page)).toBeDisabled();
  await expect(verify(page)).toBeChecked();

  // The repair does not wait for the check, which does not record its result in the URL of the repair.
  await page
    .getByRole("navigation", { name: "Playground pages" })
    .getByRole("link", { name: "Repair" })
    .click();
  await page.waitForURL(/\/playground\/repair\/$/);
  await repair(page);
  await expect(page.locator(".badge", { hasText: "repaired" })).toBeVisible();
  expect(new URL(page.url()).hash).toMatch(/^#repair=/);
});
