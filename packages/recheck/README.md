# `recheck`

> The trustworthy ReDoS checker

Some regular expressions take a very long time to match certain inputs.
An attacker who can send such an input can take down a service, which is called [ReDoS](https://makenowjust-labs.github.io/recheck/docs/intro) (regular expression denial of service).
`recheck` finds such regular expressions, and reports the evidence to judge their risk.

```js
import { check } from "recheck";

const source = "^(\\w+\\s?)+$";
const diagnostics = await check(source, "");

if (diagnostics.status === "vulnerable") {
  const { complexity, attack, hotspot } = diagnostics;
  console.log(complexity.summary); // => exponential
  console.log(attack.pattern); // => '0' + '0'.repeat(31) + 'あ'
  console.log(hotspot.map(({ start, end }) => source.slice(start, end))); // => [ '\\w' ]
}
```

You can also check a regular expression in your browser on the [Playground](https://makenowjust-labs.github.io/recheck/playground), without installing anything.

## Features

- **Evidence, not just a warning**: it reports an attack string, how the matching time grows, and the slow part of the regular expression, so you can judge how serious the problem is.
- **Precise on real-world patterns**: it analyzes most regular expressions with automata theory, and searches for an attack string by fuzzing when a regular expression is too complex for this analysis.
- **Many dialects**: it follows the syntax and behavior of the regular expressions in [JavaScript, Python, Ruby, Java, .NET, Perl, PCRE, ICU and Boost.Regex](https://makenowjust-labs.github.io/recheck/docs/dialects).
- **Confirmed on the real engine**: it can [run each attack string on the engine you use](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification), and report only the attacks that work.

`recheck` can also [suggest a better regular expression](https://makenowjust-labs.github.io/recheck/docs/repair) for a vulnerable one, which is an experimental feature.

## Install

```console
$ npm install recheck
```

The package has type definitions for TypeScript, and works in Node.js and the browser.

## Documentation

- [JavaScript Library](https://makenowjust-labs.github.io/recheck/docs/interfaces/javascript-library) describes the functions of this package.
- [Parameters](https://makenowjust-labs.github.io/recheck/docs/parameters) describes the options, such as the dialect and the timeout.
- [Diagnostics](https://makenowjust-labs.github.io/recheck/docs/diagnostics) describes the result.

To check the regular expressions in your JavaScript code, use [`eslint-plugin-redos`](https://www.npmjs.com/package/eslint-plugin-redos).
