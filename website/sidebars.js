// @ts-check

/** @type {import('@docusaurus/plugin-content-docs').SidebarsConfig} */
const sidebars = {
  docs: [
    "intro",
    "case-studies",
    {
      type: "category",
      label: "Usage",
      link: {
        type: "doc",
        id: "usage",
      },
      collapsed: false,
      items: [
        "usage/as-cli",
        "usage/as-scala-library",
        "usage/as-javascript-library",
        "usage/as-rust-library",
        "usage/as-eslint-plugin",
        {
          type: "category",
          label: "Dialects",
          link: {
            type: "doc",
            id: "usage/dialects",
          },
          items: [
            "usage/dialects/javascript",
            "usage/dialects/python",
            "usage/dialects/python-regex",
            "usage/dialects/ruby",
            "usage/dialects/java",
            "usage/dialects/dotnet",
            "usage/dialects/perl",
            "usage/dialects/pcre",
            "usage/dialects/icu",
            "usage/dialects/boost-regex",
          ],
        },
        "usage/runtime-attack-verification",
        "usage/parameters",
        "usage/diagnostics",
        "usage/repair",
      ],
    },
    {
      type: "category",
      label: "Internals",
      link: {
        type: "doc",
        id: "internals",
      },
      items: [
        "internals/how-a-check-works",
        "internals/automaton-checker",
        "internals/fuzz-checker",
        "internals/how-a-repair-works",
      ],
    },
  ],
};

module.exports = sidebars;
