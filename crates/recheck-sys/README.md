# `recheck-sys`

> The C interface of [recheck](https://makenowjust-labs.github.io/recheck/), the trustworthy ReDoS checker

Use the [`recheck`](https://crates.io/crates/recheck) crate, which wraps this crate in a safe interface.

The build script downloads the static library of recheck for the target from [the GitHub releases](https://github.com/makenowjust-labs/recheck/releases) by `curl`.
To build without a network, download `librecheck-<platform>.a.gz` of the same version beforehand, decompress it, and set its path to the environment variable `RECHECK_LIB`.
The supported platforms are macOS and Linux (glibc) on x64 and arm64.
