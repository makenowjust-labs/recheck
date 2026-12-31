// @ts-check

/** @type {import('@docusaurus/plugin-content-docs').SidebarsConfig} */
const sidebars = {
  docs: [
    "intro",
    "case-studies",
    {
      type: "category",
      label: "Interfaces",
      link: {
        type: "doc",
        id: "interfaces",
      },
      collapsed: false,
      items: [
        "interfaces/cli",
        "interfaces/scala-library",
        "interfaces/javascript-library",
        "interfaces/rust-library",
        "interfaces/eslint-plugin",
      ],
    },
    "parameters",
    {
      type: "category",
      label: "Dialects",
      link: {
        type: "doc",
        id: "dialects",
      },
      items: [
        "dialects/javascript",
        "dialects/python",
        "dialects/python-regex",
        "dialects/ruby",
        "dialects/java",
        "dialects/dotnet",
        "dialects/perl",
        "dialects/pcre",
        "dialects/icu",
        "dialects/boost-regex",
      ],
    },
    {
      type: "category",
      label: "Diagnostics",
      link: {
        type: "doc",
        id: "diagnostics",
      },
      collapsed: false,
      items: ["diagnostics/runtime-attack-verification"],
    },
    {
      type: "category",
      label: "Repair",
      link: {
        type: "doc",
        id: "repair",
      },
      collapsed: false,
      items: ["repair/rx"],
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
