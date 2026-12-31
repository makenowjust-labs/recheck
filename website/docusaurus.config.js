// @ts-check

import { execSync } from "node:child_process";
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { createRequire } from "node:module";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

import { themes } from "prism-react-renderer";
import { schema } from "recheck-parameters";
import katex from "rehype-katex";
import math from "remark-math";

import { citations } from "./src/citations.ts";

const { github: lightCodeTheme, dracula: darkCodeTheme } = themes;

const siteDir = fileURLToPath(new URL(".", import.meta.url));

const katexCss = createRequire(
  createRequire(import.meta.url).resolve("rehype-katex"),
).resolve("katex/dist/katex.min.css");

/** Publishes the schema of the parameters at its `$id`. */
const parametersSchema = () => ({
  name: "parameters-schema",
  async postBuild({ outDir }) {
    const name = new URL(schema.$id).pathname.split("/").pop();
    writeFileSync(join(outDir, name), JSON.stringify(schema, null, 2) + "\n");
  },
});

/** Release tags the Playground offers as selectable versions. */
const releaseTags = () => {
  try {
    return execSync("git tag --list 'v*'", { encoding: "utf8" })
      .split("\n")
      .filter((tag) => tag !== "");
  } catch {
    return [];
  }
};

/**
 * The paths of the WASI runtimes that the Playground runs the runtime attacks on, by the names of the dialects.
 *
 * They are the files of `runtimes.json` that `pnpm run download-runtimes` put into `static/runtimes`.
 */
const runtimes = () => {
  const { files } = JSON.parse(
    readFileSync(new URL("./runtimes.json", import.meta.url), "utf8"),
  );
  return Object.fromEntries(
    Object.entries(files)
      .filter(([name]) =>
        existsSync(new URL(`./static/runtimes/${name}`, import.meta.url)),
      )
      .flatMap(([name, { dialects }]) =>
        dialects.map((/** @type {string} */ dialect) => [
          dialect,
          `runtimes/${name}`,
        ]),
      ),
  );
};

/** @type {import('@docusaurus/types').Config} */
const config = {
  title: "recheck",
  tagline: "The trustworthy ReDoS checker",
  url: "https://makenowjust-labs.github.io",
  baseUrl: "/recheck/",
  onBrokenLinks: "throw",
  favicon: "img/favicon.svg",
  organizationName: "makenowjust-labs",
  projectName: "recheck",
  trailingSlash: true,

  markdown: {
    hooks: {
      onBrokenMarkdownImages: "warn",
      onBrokenMarkdownLinks: "warn",
    },
  },

  presets: [
    [
      "@docusaurus/preset-classic",
      /** @type {import('@docusaurus/preset-classic').Options} */
      ({
        docs: {
          sidebarPath: "./sidebars.js",
          editUrl:
            "https://github.com/makenowjust-labs/recheck/tree/main/website",
          remarkPlugins: [math],
          rehypePlugins: [katex, ...citations(siteDir, "references.bib")],
        },
        blog: {
          path: "blog",
          editUrl:
            "https://github.com/makenowjust-labs/recheck/tree/main/website/blog",
          remarkPlugins: [math],
          rehypePlugins: [katex, ...citations(siteDir, "references.bib")],
        },
        theme: {
          customCss: ["./src/css/custom.css", katexCss],
        },
      }),
    ],
  ],

  plugins: ["@docusaurus/plugin-ideal-image", parametersSchema],

  themeConfig:
    /** @type {import('@docusaurus/preset-classic').ThemeConfig} */
    ({
      navbar: {
        title: "recheck",
        logo: {
          alt: "recheck logo",
          src: "img/logo-light.svg",
          srcDark: "img/logo-dark.svg",
        },
        items: [
          {
            type: "dropdown",
            to: "/docs/intro",
            position: "left",
            label: "Docs",
            activeClassName: "navbar__link--active",
            activeBaseRegex: "/docs/",
            items: [
              {
                to: "/docs/intro",
                label: "Introduction",
              },
              {
                to: "/docs/case-studies",
                label: "Case Studies",
              },
              {
                to: "/docs/category/usage",
                label: "Usage",
                activeBaseRegex: "/docs/(category/)?usage",
              },
              {
                to: "/docs/category/internals",
                label: "Internals",
                activeBaseRegex: "/docs/(category/)?internals",
              },
            ],
          },
          {
            type: "dropdown",
            to: "/playground/",
            position: "left",
            label: "Playground",
            activeClassName: "navbar__link--active",
            items: [
              {
                to: "/playground/",
                label: "Check",
                activeBaseRegex: "/playground/?$",
              },
              {
                to: "/playground/repair/",
                label: "Repair",
              },
            ],
          },
          {
            to: "blog",
            position: "left",
            label: "Blog",
          },
          {
            href: "https://github.com/makenowjust-labs/recheck",
            position: "right",
            className: "header-github-link",
            "aria-label": "GitHub repository",
          },
        ],
      },
      footer: {
        style: "dark",
        links: [
          {
            title: "Docs",
            items: [
              {
                label: "Introduction",
                to: "/docs/intro",
              },
              {
                label: "Usage",
                to: "/docs/category/usage",
              },
              {
                label: "Internals",
                to: "/docs/category/internals",
              },
            ],
          },
          {
            title: "Try",
            items: [
              {
                label: "Playground",
                to: "/playground",
              },
            ],
          },
          {
            title: "More",
            items: [
              {
                label: "Repository",
                href: "https://github.com/makenowjust-labs/recheck",
              },
              {
                label: "Labs",
                href: "https://github.com/makenowjust-labs",
              },
            ],
          },
        ],
        copyright: `Copyright © 2020-2026 TSUYUSATO "MakeNowJust" Kitsune. Built with Docusaurus.`,
      },
      prism: {
        theme: lightCodeTheme,
        darkTheme: darkCodeTheme,
        additionalLanguages: ["bash", "java", "scala", "shell-session"],
      },
      colorMode: {
        respectPrefersColorScheme: true,
      },
      image: "img/social.png",
      algolia: {
        appId: "G4MPILTIZG",
        apiKey: "5cd3ac1c5965dcb57033451f3bd12ed8",
        indexName: "recheck",
        contextualSearch: false,
      },
    }),

  customFields: {
    latestVersion: process.env["RECHECK_LATEST_VERSION"] ?? "0.0.0-dev",
    commit: process.env["RECHECK_COMMIT"] ?? "",
    tags: releaseTags(),
    runtimes: runtimes(),
  },
};

export default config;
