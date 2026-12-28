# `recheck`

> The trustworthy ReDoS checker

```rust
use recheck::{Diagnostics, Parameters, check};

let diagnostics = check("^(a|a)*$", "", &Parameters::default())?;
if let Diagnostics::Vulnerable(vulnerable) = diagnostics {
    println!("{}: {}", vulnerable.complexity.summary, vulnerable.attack.pattern);
}
# Ok::<(), recheck::Error>(())
```

See [the official documentation](https://makenowjust-labs.github.io/recheck/) for the parameters and the diagnostics.

The build downloads the static library of recheck from the GitHub releases (see [`recheck-sys`](https://crates.io/crates/recheck-sys)).
The supported platforms are macOS and Linux (glibc) on x64 and arm64.
