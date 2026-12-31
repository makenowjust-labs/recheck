# `eslint-plugin-redos`

> ESLint plugin for catching ReDoS vulnerability

Some regular expressions take a very long time to match certain inputs.
An attacker who can send such an input can take down a service, which is called [ReDoS](https://makenowjust-labs.github.io/recheck/docs/intro) (regular expression denial of service).
This plugin finds such regular expressions in your code with [`recheck`](https://www.npmjs.com/package/recheck) when you run ESLint.

For example, this code has two of them.

```js
const isWords = (text) => /^(\w+\s?)+$/.test(text);
const trimEnd = (text) => text.replace(/\s+$/, "");
```

```console
$ npx eslint .

index.js
  1:27  error  Found a ReDoS vulnerable RegExp (exponential)            redos/no-vulnerable
  2:40  error  Found a ReDoS vulnerable RegExp (2nd degree polynomial)  redos/no-vulnerable

✖ 2 problems (2 errors, 0 warnings)
```

## Usage

Install the plugin with ESLint.

```console
$ npm install --save-dev eslint eslint-plugin-redos
```

Then add the recommended configuration to `eslint.config.js`.

```js
import { defineConfig } from "eslint/config";
import redosPlugin from "eslint-plugin-redos";

export default defineConfig([redosPlugin.configs.flat.recommended]);
```

The plugin has one rule, `redos/no-vulnerable`.
It checks the regular expression literals, and the calls of `RegExp` with string literals.

See [As ESLint Plugin](https://makenowjust-labs.github.io/recheck/docs/usage/as-eslint-plugin) for the options of the rule, how to reduce the time, and the configuration for ESLint v8 or earlier.

## When a Regular Expression Is Reported

Not every slow regular expression is a vulnerability: it depends on who can send the input, and on how long the input can be.
Paste the regular expression into the [Playground](https://makenowjust-labs.github.io/recheck/playground) to see an attack string and the slow part, and judge the risk with them.
