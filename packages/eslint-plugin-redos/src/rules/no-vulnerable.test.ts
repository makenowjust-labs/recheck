import { RuleTester } from "eslint";

import rule from "./no-vulnerable";

const tester = new RuleTester({
  languageOptions: {
    parserOptions: { ecmaVersion: 2015 },
  },
});

tester.run("no-vulnerable", rule, {
  valid: [
    { code: `const x = /a/;` },
    {
      code: `const x = /^(a|a)*$/;`,
      options: [{ permittableComplexities: ["exponential"] }],
    },
    {
      code: `const x = /^a*a*$/;`,
      options: [{ permittableComplexities: ["polynomial"] }],
    },
    {
      code: `const x = /^a$/;`,
      options: [{ timeout: null }],
    },
    {
      code: `const x = /^a$/;`,
      options: [{ timeout: 1000 }],
    },
    {
      code: `const x = new NotRegExp('^(a|a)*$');`,
    },
    {
      code: `const x = NotRegExp('^(a|a)*$');`,
    },
    {
      code: `const x = /^(a+)\\1*$/; // ignoreErrors: true`,
      options: [{ checker: "automaton", ignoreErrors: true }],
    },
    { code: `const x = RegExp();` },
    { code: `const x = RegExp('', '', '');` },
    { code: `const x = RegExp(1, 2);` },
    {
      code: `const x = /^a$/;`,
      options: [
        {
          accelerationMode: "auto",
          attackLimit: 1500000000,
          attackTimeout: 1000,
          checker: "auto",
          crossoverSize: 25,
          exponentialAttackLimit: 50000000,
          incubationLimit: 25000,
          incubationTimeout: 250,
          maxAttackStringSize: 300000,
          maxDFASize: 10000,
          maxDegree: 4,
          maxGeneStringSize: 2400,
          maxGenerationSize: 100,
          maxInitialGenerationSize: 500,
          maxIteration: 10,
          maxNFASize: 35000,
          maxPatternSize: 1500,
          maxRuntimeAttackStringSize: 300000,
          maxRepeatCount: 25,
          maxSimpleRepeatCount: 30,
          mutationSize: 50,
          randomSeed: 0,
          runtimeAttack: false,
          runtimeAttackCommand: { javascript: "node" },
          runtimeAttackLimit: 1500000000,
          runtimeAttackTimeout: 1000,
          seeder: "static",
          seedingLimit: 1000,
          seedingTimeout: 100,
          timeout: 10000,
        },
      ],
    },
    // TODO: Support template literals.
    { code: `const x = RegExp(\`^a*a*$\`);` },
  ],
  invalid: [
    {
      code: `const x = /^(a|a)*$/;`,
      errors: [{ message: "Found a ReDoS vulnerable RegExp (exponential)." }],
    },
    {
      code: `const x = /^a*a*$/;`,
      errors: [
        { message: "Found a ReDoS vulnerable RegExp (2nd degree polynomial)." },
      ],
    },
    {
      code: `const x = /^(a+)\\1*$/; // ignoreErrors: false`,
      options: [{ checker: "automaton", ignoreErrors: false }],
      errors: [
        {
          message:
            "Error on ReDoS vulnerability check: back-reference (unsupported)",
        },
      ],
    },
    {
      code: `const x = new RegExp('(');`,
      options: [{ ignoreErrors: false }],
      errors: [
        {
          message:
            "Error on ReDoS vulnerability check: Unclosed group at 1 (invalid)",
        },
      ],
    },
    {
      code: `const x = new RegExp('^(a|a)*$');`,
      errors: [{ message: "Found a ReDoS vulnerable RegExp (exponential)." }],
    },
    {
      code: `const x = new RegExp('^(a|a)*$', '');`,
      errors: [{ message: "Found a ReDoS vulnerable RegExp (exponential)." }],
    },
    {
      code: `const x = RegExp('^(a|a)*$');`,
      errors: [{ message: "Found a ReDoS vulnerable RegExp (exponential)." }],
    },
    {
      code: `const x = RegExp('^(a|a)*$', '');`,
      errors: [{ message: "Found a ReDoS vulnerable RegExp (exponential)." }],
    },
    {
      code: `const x = /^.*$/;`,
      options: [{ timeout: 0, ignoreErrors: false }],
      errors: [{ message: "Error on ReDoS vulnerability check: timeout" }],
    },
  ],
});

test("no-vulnerable: the options exclude the logger and the dialect parameters", () => {
  const [options] = rule.meta!.schema as [
    { properties: Record<string, unknown> },
  ];
  expect(options.properties).toHaveProperty("timeout");
  expect(options.properties).toHaveProperty("maxDegree");
  for (const name of ["logger", "dialect"]) {
    expect(options.properties).not.toHaveProperty(name);
  }
});

test("no-vulnerable: the option of a map has the keys of the schema only", () => {
  const [options] = rule.meta!.schema as [
    { properties: Record<string, unknown> },
  ];
  expect(options.properties["runtimeAttackCommand"]).toMatchObject({
    type: "object",
    properties: { javascript: { type: "string" } },
    additionalProperties: false,
  });
});
