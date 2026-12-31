# `recheck`

> The trustworthy ReDoS checker

Some regular expressions take a very long time to match certain inputs.
An attacker who can send such an input can take down a service, which is called [ReDoS](https://makenowjust-labs.github.io/recheck/docs/intro) (regular expression denial of service).
`recheck` finds such regular expressions, and reports the evidence to judge their risk.

```rust
use recheck::{Parameters, check};

fn main() -> Result<(), recheck::Error> {
    let json = check(r"^(\w+\s?)+$", "", &Parameters::default())?;
    println!("{}", json.format(false)?);
    Ok(())
}
```

It prints the following.

```text
Input         : /^(\w+\s?)+$/
Dialect       : javascript
Usage         : match
Status        : vulnerable
Complexity    : exponential
Attack string : '0' + '0'.repeat(31) + 'あ'
Hotspot       :
  2–4: hot `\w`
Checker       : automaton
```

`Hotspot` lists the slow parts with their positions in the regular expression, and `format(true)` highlights them with colors instead.
`json.parse()` returns the result as `Diagnostics`, an `enum` to use in your program.

You can also check a regular expression in your browser on the [Playground](https://makenowjust-labs.github.io/recheck/playground).

## Features

- **Evidence, not just a warning**: it reports an attack string, how the matching time grows, and the slow part of the regular expression, so you can judge how serious the problem is.
- **Precise on real-world patterns**: it analyzes most regular expressions with automata theory, and searches for an attack string by fuzzing when a regular expression is too complex for this analysis.
- **Many dialects**: it follows the syntax and behavior of the regular expressions in [JavaScript, Python, Ruby, Java, .NET, Perl, PCRE, ICU and Boost.Regex](https://makenowjust-labs.github.io/recheck/docs/dialects).
- **Confirmed on the real engine**: it can [run each attack string on the engine you use](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification), and report only the attacks that work.

`recheck` can also [suggest a better regular expression](https://makenowjust-labs.github.io/recheck/docs/repair) for a vulnerable one, which is an experimental feature.

The default dialect is JavaScript.
There is no dialect for the [`regex`](https://crates.io/crates/regex) crate, which matches in linear time, so use this crate for the regular expressions of the other languages and libraries.

## Install

```console
$ cargo add recheck
```

The build downloads the static library of recheck from the GitHub releases (see [`recheck-sys`](https://crates.io/crates/recheck-sys)).
The supported platforms are macOS and Linux (glibc) on x64 and arm64.

This crate is experimental, so its API may change incompatibly even in a minor or patch release.

## Documentation

- [Rust Library](https://makenowjust-labs.github.io/recheck/docs/interfaces/rust-library) describes how to use this crate.
- [Parameters](https://makenowjust-labs.github.io/recheck/docs/parameters) describes the options, such as the dialect and the timeout.
- [Diagnostics](https://makenowjust-labs.github.io/recheck/docs/diagnostics) describes the result.
