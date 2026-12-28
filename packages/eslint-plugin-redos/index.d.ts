import type { Linter, Rule } from "eslint";

declare const plugin: {
  meta: {
    name: string;
    version: string;
  },
  rules: {
    "no-vulnerable": Rule.RuleModule;
  },
  configs: {
    recommended: Linter.LegacyConfig;
    // `ESLint.Plugin` requires every value of `configs` to be a config.
    flat: Linter.Config & {
      recommended: Linter.Config;
    };
  };
};

export = plugin;
