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
    flat: {
      recommended: Linter.Config;
    };
  };
};

export = plugin;
