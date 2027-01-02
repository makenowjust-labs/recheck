# dev

Fixes:

- [#2177](https://github.com/makenowjust-labs/recheck/pull/2177) Find the attacks on strings whose growth stops at the counts of the pattern ([@makenowjust](https://github.com/makenowjust))
- [#2181](https://github.com/makenowjust-labs/recheck/pull/2181) Restructure the fuzz checker, and improve its seeds and attacks ([@makenowjust](https://github.com/makenowjust))
- [#2185](https://github.com/makenowjust-labs/recheck/pull/2185) Improve the search of the fuzz checker and the attacks of the runtime-attack verification ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#2174](https://github.com/makenowjust-labs/recheck/pull/2174) Add a blog article about v5.0.0 ([@makenowjust](https://github.com/makenowjust))
- [#2184](https://github.com/makenowjust-labs/recheck/pull/2184) Update the copyright year to 2027 ([@makenowjust](https://github.com/makenowjust))
- [#2180](https://github.com/makenowjust-labs/recheck/pull/2180) Keep only the input and the result in the example of the top page ([@makenowjust](https://github.com/makenowjust))

# 5.0.0 (2026-12-31)

New Features:

- [#1946](https://github.com/makenowjust-labs/recheck/pull/1946) Add a case studies page to the website ([@makenowjust](https://github.com/makenowjust))
- [#1947](https://github.com/makenowjust-labs/recheck/pull/1947) Add a blog article about v4.6, playground, and case studies ([@makenowjust](https://github.com/makenowjust))
- [#378](https://github.com/makenowjust-labs/recheck/pull/378) Support other regex dialects: Ruby, Python, Java, .NET, Perl, PCRE ([@makenowjust](https://github.com/makenowjust))
- [#1977](https://github.com/makenowjust-labs/recheck/pull/1977) Add a printer of the AST that keeps the written forms ([@makenowjust](https://github.com/makenowjust))
- [#1978](https://github.com/makenowjust-labs/recheck/pull/1978) Support look-ahead assertions in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#1980](https://github.com/makenowjust-labs/recheck/pull/1980) Support bounded look-behind assertions in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#1981](https://github.com/makenowjust-labs/recheck/pull/1981) Support unbounded look-behind assertions in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#1983](https://github.com/makenowjust-labs/recheck/pull/1983) Support atomic groups in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#1987](https://github.com/makenowjust-labs/recheck/pull/1987) Add an upper-bound analysis to the fuzz checker ([@makenowjust](https://github.com/makenowjust))
- [#1988](https://github.com/makenowjust-labs/recheck/pull/1988) Expand the back-references in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#2007](https://github.com/makenowjust-labs/recheck/pull/2007) Add the parameters of the constants of the fuzz checker and of the memoization ([@makenowjust](https://github.com/makenowjust))
- [#2008](https://github.com/makenowjust-labs/recheck/pull/2008) Add the alphabetRepresentative and attackStringCharacteristics parameters ([@makenowjust](https://github.com/makenowjust))
- [#2009](https://github.com/makenowjust-labs/recheck/pull/2009) Look for another attack with the fuzz checker when every attack of the automaton checker is refuted ([@makenowjust](https://github.com/makenowjust))
- [#2019](https://github.com/makenowjust-labs/recheck/pull/2019) Add the python-regex, icu and boost-regex dialects ([@makenowjust](https://github.com/makenowjust))
- [#2024](https://github.com/makenowjust-labs/recheck/pull/2024) Support the POSIX leftmost-longest match of python-regex and Boost.Regex ([@makenowjust](https://github.com/makenowjust))
- [#2026](https://github.com/makenowjust-labs/recheck/pull/2026) Add the match flags match_not_null, match_not_initial_null, match_not_dot_null and match_single_line of Boost.Regex ([@makenowjust](https://github.com/makenowjust))
- [#2044](https://github.com/makenowjust-labs/recheck/pull/2044) Add the runtimeAttackCommand parameter ([@makenowjust](https://github.com/makenowjust))
- [#2114](https://github.com/makenowjust-labs/recheck/pull/2114) Add the usage setting to the dialects ([@makenowjust](https://github.com/makenowjust))
- [#2119](https://github.com/makenowjust-labs/recheck/pull/2119) Support Perl's extended bracketed character classes ([@makenowjust](https://github.com/makenowjust))
- [#2125](https://github.com/makenowjust-labs/recheck/pull/2125) Add the usages match-loop and prefix-match-loop to the dialects ([@makenowjust](https://github.com/makenowjust))
- [#2127](https://github.com/makenowjust-labs/recheck/pull/2127) Run the runtime attacks in the browser ([@makenowjust](https://github.com/makenowjust))
- [#2138](https://github.com/makenowjust-labs/recheck/pull/2138) Handle the conditionals on groups in the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#2144](https://github.com/makenowjust-labs/recheck/pull/2144) Build recheck with Scala Native ([@makenowjust](https://github.com/makenowjust))
- [#2157](https://github.com/makenowjust-labs/recheck/pull/2157) Add the Rust library ([@makenowjust](https://github.com/makenowjust))
- [#2160](https://github.com/makenowjust-labs/recheck/pull/2160) Add repair, which suggests a better regular expression ([@makenowjust](https://github.com/makenowjust))
- [#2169](https://github.com/makenowjust-labs/recheck/pull/2169) Add the edits to the results of repair, and show their diff ([@makenowjust](https://github.com/makenowjust))

Changes:

- [#2040](https://github.com/makenowjust-labs/recheck/pull/2040) Merge the Scala modules into resyntax and recheck ([@makenowjust](https://github.com/makenowjust))
- [#2041](https://github.com/makenowjust-labs/recheck/pull/2041) Split the checker of the diagnostics from the one of the parameters ([@makenowjust](https://github.com/makenowjust))
- [#2042](https://github.com/makenowjust-labs/recheck/pull/2042) Split the common package by role ([@makenowjust](https://github.com/makenowjust))
- [#2111](https://github.com/makenowjust-labs/recheck/pull/2111) Make the AST a red-green tree that keeps the source ([@makenowjust](https://github.com/makenowjust))
- [#2005](https://github.com/makenowjust-labs/recheck/pull/2005) Add the calibrate-runtime-attack subcommand, which recommends the runtime-attack timeout; removed in [#2117](https://github.com/makenowjust-labs/recheck/pull/2117) ([@makenowjust](https://github.com/makenowjust))
- [#2117](https://github.com/makenowjust-labs/recheck/pull/2117) Add the runtimeAttack parameter and remove the calibrate-runtime-attack and generate-runtime-attack-script subcommands ([@makenowjust](https://github.com/makenowjust))
- [#2143](https://github.com/makenowjust-labs/recheck/pull/2143) Follow JSON-RPC 2.0 in the protocol of recheck agent ([@makenowjust](https://github.com/makenowjust))
- [#2151](https://github.com/makenowjust-labs/recheck/pull/2151) Take the usage from the g flag by default in JavaScript and Perl ([@makenowjust](https://github.com/makenowjust))
- [#2163](https://github.com/makenowjust-labs/recheck/pull/2163) Rename --enable-log of the CLI to --verbose ([@makenowjust](https://github.com/makenowjust))
- [#2166](https://github.com/makenowjust-labs/recheck/pull/2166) Remove the seeder parameter ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#1948](https://github.com/makenowjust-labs/recheck/pull/1948) Give the #1865 fuzz test a long attack timeout ([@makenowjust](https://github.com/makenowjust))
- [#1949](https://github.com/makenowjust-labs/recheck/pull/1949) Cancel the remaining checks under the lock when the agent input ends ([@makenowjust](https://github.com/makenowjust))
- [#1972](https://github.com/makenowjust-labs/recheck/pull/1972) Read a{,} as a* in the python dialect ([@makenowjust](https://github.com/makenowjust))
- [#1973](https://github.com/makenowjust-labs/recheck/pull/1973) Keep the value of a capture until it closes, which a back-reference in it sees ([@makenowjust](https://github.com/makenowjust))
- [#1976](https://github.com/makenowjust-labs/recheck/pull/1976) Speed up the VM interpreter ([@makenowjust](https://github.com/makenowjust))
- [#1984](https://github.com/makenowjust-labs/recheck/pull/1984) Make the interruption test of the exec platform deterministic ([@makenowjust](https://github.com/makenowjust))
- [#1989](https://github.com/makenowjust-labs/recheck/pull/1989) Speed up the automaton checker ([@makenowjust](https://github.com/makenowjust))
- [#1990](https://github.com/makenowjust-labs/recheck/pull/1990) Estimate the growth of the fuzz candidates before the attacks ([@makenowjust](https://github.com/makenowjust))
- [#1991](https://github.com/makenowjust-labs/recheck/pull/1991) Speed up the VM for the fuzz checker ([@makenowjust](https://github.com/makenowjust))
- [#1997](https://github.com/makenowjust-labs/recheck/pull/1997) Measure the growth of the fuzz candidates by the differences of the steps ([@makenowjust](https://github.com/makenowjust))
- [#1998](https://github.com/makenowjust-labs/recheck/pull/1998) Prove more patterns safe by the upper bound before fuzzing ([@makenowjust](https://github.com/makenowjust))
- [#1999](https://github.com/makenowjust-labs/recheck/pull/1999) Speed up the matching loop of the VM and the coverage of the fuzz checker ([@makenowjust](https://github.com/makenowjust))
- [#2002](https://github.com/makenowjust-labs/recheck/pull/2002) Stop building the automata early when the NFA with look-ahead exceeds the size limit ([@makenowjust](https://github.com/makenowjust))
- [#2003](https://github.com/makenowjust-labs/recheck/pull/2003) Add the cold temperature of a hotspot, and tell the temperatures by the loops of the attack ([@makenowjust](https://github.com/makenowjust))
- [#2004](https://github.com/makenowjust-labs/recheck/pull/2004) Keep the hashes of the branches and the stops of the automata ([@makenowjust](https://github.com/makenowjust))
- [#2010](https://github.com/makenowjust-labs/recheck/pull/2010) Memoize the runs that take the heat of a fuzz attack ([@makenowjust](https://github.com/makenowjust))
- [#2015](https://github.com/makenowjust-labs/recheck/pull/2015) Start the IDA search only from the states of the same look-ahead DFA state ([@makenowjust](https://github.com/makenowjust))
- [#2014](https://github.com/makenowjust-labs/recheck/pull/2014) Run Ruby without RubyGems on the runtime attack ([@makenowjust](https://github.com/makenowjust))
- [#2013](https://github.com/makenowjust-labs/recheck/pull/2013) Enforce GC of the agent only after no check runs for a second ([@makenowjust](https://github.com/makenowjust))
- [#2025](https://github.com/makenowjust-labs/recheck/pull/2025) Print the version once before the timeouts in the test of Platform.compile ([@makenowjust](https://github.com/makenowjust))
- [#2028](https://github.com/makenowjust-labs/recheck/pull/2028) Follow Unicode 18's GB9c in grapheme clusters, and update regex to 2026.11.15 ([@makenowjust](https://github.com/makenowjust))
- [#2120](https://github.com/makenowjust-labs/recheck/pull/2120) Match the last literal of python-regex in two ways when it is folded to several characters ([@makenowjust](https://github.com/makenowjust))
- [#2123](https://github.com/makenowjust-labs/recheck/pull/2123) Report an unclosed class when a comment after `-` reaches the end in Java ([@makenowjust](https://github.com/makenowjust))
- [#2124](https://github.com/makenowjust-labs/recheck/pull/2124) Fix internal errors on fuzzy constraints and look-behinds, and mark the unreachable cases ([@makenowjust](https://github.com/makenowjust))
- [#2126](https://github.com/makenowjust-labs/recheck/pull/2126) Fix a stack overflow on decimals in python-regex's properties ([@makenowjust](https://github.com/makenowjust))
- [#2134](https://github.com/makenowjust-labs/recheck/pull/2134) Fix a stack overflow on long patterns, and report the errors thrown in a check ([@makenowjust](https://github.com/makenowjust))
- [#2135](https://github.com/makenowjust-labs/recheck/pull/2135) Report the patterns that take exponential time up to the counts of their repetitions ([@makenowjust](https://github.com/makenowjust))
- [#2137](https://github.com/makenowjust-labs/recheck/pull/2137) Rename the usage prefix-match-loop to contiguous-match-loop ([@makenowjust](https://github.com/makenowjust))
- [#2140](https://github.com/makenowjust-labs/recheck/pull/2140) Keep lone surrogates of the pattern in JSON ([@makenowjust](https://github.com/makenowjust))
- [#2145](https://github.com/makenowjust-labs/recheck/pull/2145) Support the logger parameter in checkSync on the synckit backend ([@makenowjust](https://github.com/makenowjust))
- [#2146](https://github.com/makenowjust-labs/recheck/pull/2146) Cancel queued checks as soon as their signal is aborted ([@makenowjust](https://github.com/makenowjust))
- [#2141](https://github.com/makenowjust-labs/recheck/pull/2141) Report the patterns that need separate counts of their repetitions to take exponential time ([@makenowjust](https://github.com/makenowjust))
- [#2149](https://github.com/makenowjust-labs/recheck/pull/2149) Fix the type declarations of recheck and the ESLint plugin ([@makenowjust](https://github.com/makenowjust))
- [#2148](https://github.com/makenowjust-labs/recheck/pull/2148) Memoize the runs of patterns with references once they repeat too much work ([@makenowjust](https://github.com/makenowjust))
- [#2150](https://github.com/makenowjust-labs/recheck/pull/2150) Count the steps of the look-behinds for the upper bound ([@makenowjust](https://github.com/makenowjust))
- [#2164](https://github.com/makenowjust-labs/recheck/pull/2164) Compare the matches of the repeated searches in repair ([@makenowjust](https://github.com/makenowjust))
- [#2167](https://github.com/makenowjust-labs/recheck/pull/2167) Tell when the runtime attack is not run or an attack string is too long ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#1945](https://github.com/makenowjust-labs/recheck/pull/1945) Add CITATION.cff ([@makenowjust](https://github.com/makenowjust))
- [#1944](https://github.com/makenowjust-labs/recheck/pull/1944) Remove .yarnrc ([@makenowjust](https://github.com/makenowjust))
- [#1950](https://github.com/makenowjust-labs/recheck/pull/1950) Remove `.git-blame-ignore-revs` ([@makenowjust](https://github.com/makenowjust))
- [#1951](https://github.com/makenowjust-labs/recheck/pull/1951) Add Loofah CVE-2022-23514 to Case Studies ([@makenowjust](https://github.com/makenowjust))
- [#1829](https://github.com/makenowjust-labs/recheck/pull/1829) Update dependency sbt/sbt to v2.0.12 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1952](https://github.com/makenowjust-labs/recheck/pull/1952) Update dependency node to v26 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1961](https://github.com/makenowjust-labs/recheck/pull/1961) Update Node to 26.13.0, Python to 3.15.2 and Ruby to 4.0.9 ([@makenowjust](https://github.com/makenowjust))
- [#1964](https://github.com/makenowjust-labs/recheck/pull/1964) Cache the builds of PHP and PCRE2 apart from the other mise tools ([@makenowjust](https://github.com/makenowjust))
- [#1965](https://github.com/makenowjust-labs/recheck/pull/1965) Show the dialects by their names in the Playground ([@makenowjust](https://github.com/makenowjust))
- [#1962](https://github.com/makenowjust-labs/recheck/pull/1962) Update dependency @playwright/test to v1.65.0 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1966](https://github.com/makenowjust-labs/recheck/pull/1966) Offer the beta releases in the Playground ([@makenowjust](https://github.com/makenowjust))
- [#1971](https://github.com/makenowjust-labs/recheck/pull/1971) Look up mise's Perl versions in relocatable-perl, and wait a day for a release ([@makenowjust](https://github.com/makenowjust))
- [#1985](https://github.com/makenowjust-labs/recheck/pull/1985) Update dependency jdx/mise to v2026.11.6 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1986](https://github.com/makenowjust-labs/recheck/pull/1986) Update dependency scala to v3.10.1 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1993](https://github.com/makenowjust-labs/recheck/pull/1993) Make the Update CHANGELOG.md workflow survive stacked merges, and backfill the lost entries ([@makenowjust](https://github.com/makenowjust))
- [#2011](https://github.com/makenowjust-labs/recheck/pull/2011) Document the optimizations of the engines that recheck does not implement ([@makenowjust](https://github.com/makenowjust))
- [#2023](https://github.com/makenowjust-labs/recheck/pull/2023) Offer only the dialects of the selected build in the Playground ([@makenowjust](https://github.com/makenowjust))
- [#2022](https://github.com/makenowjust-labs/recheck/pull/2022) Update Node to 26.13.1 ([@makenowjust](https://github.com/makenowjust))
- [#2021](https://github.com/makenowjust-labs/recheck/pull/2021) Support .NET 11 in the dotnet dialect ([@makenowjust](https://github.com/makenowjust))
- [#2027](https://github.com/makenowjust-labs/recheck/pull/2027) Type the next frame of a failure in the VM, whose match the exhaustivity check did not see through ([@makenowjust](https://github.com/makenowjust))
- [#2033](https://github.com/makenowjust-labs/recheck/pull/2033) Sleep only for the compilation in the fake compiler of ExecutorSuite ([@makenowjust](https://github.com/makenowjust))
- [#2037](https://github.com/makenowjust-labs/recheck/pull/2037) Update Ruby to 4.0.10 and regex to 2026.11.18 ([@makenowjust](https://github.com/makenowjust))
- [#2039](https://github.com/makenowjust-labs/recheck/pull/2039) Update regex to 2026.11.19 ([@makenowjust](https://github.com/makenowjust))
- [#2071](https://github.com/makenowjust-labs/recheck/pull/2071) Update Node to 26.14.0 and regex to 2026.12.2 ([@makenowjust](https://github.com/makenowjust))
- [#2072](https://github.com/makenowjust-labs/recheck/pull/2072) Write the runtime versions only where they matter ([@makenowjust](https://github.com/makenowjust))
- [#2108](https://github.com/makenowjust-labs/recheck/pull/2108) Update Node to 26.15.1, Python to 3.15.3, Perl to 5.44.0.1 and regex to 2026.12.23 ([@makenowjust](https://github.com/makenowjust))
- [#2043](https://github.com/makenowjust-labs/recheck/pull/2043) Run the runtime attacks in the checkers by RuntimeAttacker ([@makenowjust](https://github.com/makenowjust))
- [#2109](https://github.com/makenowjust-labs/recheck/pull/2109) Update munit to 1.3.7 and sbt-scalajs to 1.23.0 ([@makenowjust](https://github.com/makenowjust))
- [#2045](https://github.com/makenowjust-labs/recheck/pull/2045) Test ReDoS.check by the snapshots of the diagnostics ([@makenowjust](https://github.com/makenowjust))
- [#2047](https://github.com/makenowjust-labs/recheck/pull/2047) Put the arguments carrying the parameters last in the order of the schema ([@makenowjust](https://github.com/makenowjust))
- [#2110](https://github.com/makenowjust-labs/recheck/pull/2110) Fix the stalls of sbt and the test timeout on CI ([@makenowjust](https://github.com/makenowjust))
- [#2116](https://github.com/makenowjust-labs/recheck/pull/2116) Fix the flaky test of Interpreter.runWithTimeout ([@makenowjust](https://github.com/makenowjust))
- [#2121](https://github.com/makenowjust-labs/recheck/pull/2121) Update Ruby to 4.1.0 ([@makenowjust](https://github.com/makenowjust))
- [#2122](https://github.com/makenowjust-labs/recheck/pull/2122) Fix the unstable coverage and cover the lines missed by the tests ([@makenowjust](https://github.com/makenowjust))
- [#2129](https://github.com/makenowjust-labs/recheck/pull/2129) Point the Maven Central badge of README.md to recheck_3 ([@makenowjust](https://github.com/makenowjust))
- [#2132](https://github.com/makenowjust-labs/recheck/pull/2132) Add a page about the CLI to the docs ([@makenowjust](https://github.com/makenowjust))
- [#2133](https://github.com/makenowjust-labs/recheck/pull/2133) Check the versions of the runtimes before the runtime tests ([@makenowjust](https://github.com/makenowjust))
- [#2139](https://github.com/makenowjust-labs/recheck/pull/2139) Add GC Forms and seven projects linting with eslint-plugin-redos to Case Studies ([@makenowjust](https://github.com/makenowjust))
- [#2142](https://github.com/makenowjust-labs/recheck/pull/2142) Update regex to 2026.12.28 ([@makenowjust](https://github.com/makenowjust))
- [#2147](https://github.com/makenowjust-labs/recheck/pull/2147) Cache the local cache of sbt on CI ([@makenowjust](https://github.com/makenowjust))
- [#2154](https://github.com/makenowjust-labs/recheck/pull/2154) Remove the README of the recheck-cli module ([@makenowjust](https://github.com/makenowjust))
- [#2155](https://github.com/makenowjust-labs/recheck/pull/2155) Name the values of UnitMode unitMode and the ones of IRPattern ir ([@makenowjust](https://github.com/makenowjust))
- [#2159](https://github.com/makenowjust-labs/recheck/pull/2159) Give the Maven Central release and the deep recursion test enough time ([@makenowjust](https://github.com/makenowjust))
- [#2168](https://github.com/makenowjust-labs/recheck/pull/2168) Take what a repair keeps in RepairParameters in the Rust crate ([@makenowjust](https://github.com/makenowjust))
- [#2165](https://github.com/makenowjust-labs/recheck/pull/2165) Rename the equivalent comparison of repair to same, and tell what it does not keep ([@makenowjust](https://github.com/makenowjust))
- [#2170](https://github.com/makenowjust-labs/recheck/pull/2170) Renew the website, and move what a repair keeps into its comparison ([@makenowjust](https://github.com/makenowjust))
- [#2171](https://github.com/makenowjust-labs/recheck/pull/2171) Read only the names of the parameters from the schema in the lint ([@makenowjust](https://github.com/makenowjust))
- [#2172](https://github.com/makenowjust-labs/recheck/pull/2172) Update regex to 2026.12.32 ([@makenowjust](https://github.com/makenowjust))
- [#2173](https://github.com/makenowjust-labs/recheck/pull/2173) Update the runtimes of the Playground to v2026.12.31 ([@makenowjust](https://github.com/makenowjust))

# 4.6.2 (2026-10-26)

New Features:

- [#1931](https://github.com/makenowjust-labs/recheck/pull/1931) Fix #1831: add permalinks to the Playground  ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#1939](https://github.com/makenowjust-labs/recheck/pull/1939) Check the step growth before executing an attack string ([@makenowjust](https://github.com/makenowjust))
- [#1940](https://github.com/makenowjust-labs/recheck/pull/1940) Stop the fuzz seeder from expanding a back-reference to an enclosing capture ([@makenowjust](https://github.com/makenowjust))
- [#1943](https://github.com/makenowjust-labs/recheck/pull/1943) Reproduce #1865 with a synthetic linear pattern in the fuzz test ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#1930](https://github.com/makenowjust-labs/recheck/pull/1930) Improve CI cache ([@makenowjust](https://github.com/makenowjust))
- [#1934](https://github.com/makenowjust-labs/recheck/pull/1934) Add FUNDING.yml ([@makenowjust](https://github.com/makenowjust))
- [#1933](https://github.com/makenowjust-labs/recheck/pull/1933) Point the Maven Central badge at the Scala 3 artifact ([@makenowjust](https://github.com/makenowjust))
- [#1935](https://github.com/makenowjust-labs/recheck/pull/1935) Register the reference anchors with Docusaurus ([@makenowjust](https://github.com/makenowjust))
- [#1936](https://github.com/makenowjust-labs/recheck/pull/1936) Build and test the native binary for pull requests on Linux ([@makenowjust](https://github.com/makenowjust))
- [#1937](https://github.com/makenowjust-labs/recheck/pull/1937) Run TypeScript with Node's type stripping ([@makenowjust](https://github.com/makenowjust))
- [#1938](https://github.com/makenowjust-labs/recheck/pull/1938) Update docs ([@makenowjust](https://github.com/makenowjust))
- [#1941](https://github.com/makenowjust-labs/recheck/pull/1941) Add .zenodo.json ([@makenowjust](https://github.com/makenowjust))
- [#1942](https://github.com/makenowjust-labs/recheck/pull/1942) Leave the generated Unicode data out of coverage instrumentation ([@makenowjust](https://github.com/makenowjust))

# 4.6.1 (2026-10-25)

New Features:

- [#1927](https://github.com/makenowjust-labs/recheck/pull/1927) Fix #1619: provide ES modules of the `recheck` package ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#1925](https://github.com/makenowjust-labs/recheck/pull/1925) Add codecov.yml ([@makenowjust](https://github.com/makenowjust))
- [#1926](https://github.com/makenowjust-labs/recheck/pull/1926) Retire scala steward ([@makenowjust](https://github.com/makenowjust))
- [#1928](https://github.com/makenowjust-labs/recheck/pull/1928) Publish only the packages missing from npm ([@makenowjust](https://github.com/makenowjust))
- [#1929](https://github.com/makenowjust-labs/recheck/pull/1929) Replace lerna with pnpm's own commands ([@makenowjust](https://github.com/makenowjust))

# 4.6.0 (2026-10-25)

New Features:

- [#1636](https://github.com/makenowjust-labs/recheck/pull/1636) Add a Linux ARM64 build ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#1615](https://github.com/makenowjust-labs/recheck/pull/1615) Support ESLint flat config ([@makenowjust](https://github.com/makenowjust))
- [#1620](https://github.com/makenowjust-labs/recheck/pull/1620) Fix #1616: resolve the windows path issue ([@makenowjust](https://github.com/makenowjust))
- [#1631](https://github.com/makenowjust-labs/recheck/pull/1631) Switch to pnpm ([@makenowjust](https://github.com/makenowjust))
- [#1638](https://github.com/makenowjust-labs/recheck/pull/1638) Fix `ReDoS.checkAuto` test for preventing flaky test ([@makenowjust](https://github.com/makenowjust))
- [#1651](https://github.com/makenowjust-labs/recheck/pull/1651) Update sources to Scala 3 ([@makenowjust](https://github.com/makenowjust))
- [#1697](https://github.com/makenowjust-labs/recheck/pull/1697) Add `d.ts` to the ESLint plugin ([@makenowjust](https://github.com/makenowjust))
- [#1912](https://github.com/makenowjust-labs/recheck/pull/1912) Fix #1910: explicitly set the stdio encoding to UTF-8 ([@makenowjust](https://github.com/makenowjust))
- [#1919](https://github.com/makenowjust-labs/recheck/pull/1919) Fix #1741: do not anchor the end of a sticky pattern ([@makenowjust](https://github.com/makenowjust))
- [#1920](https://github.com/makenowjust-labs/recheck/pull/1920) Fix #1546: make the cache file robust against concurrent writers ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#1583](https://github.com/makenowjust-labs/recheck/pull/1583) Update circe-generic to 0.14.15 ([@makenowjust](https://github.com/makenowjust))
- [#1577](https://github.com/makenowjust-labs/recheck/pull/1577) Update circe-scalajs to 0.14.15 ([@makenowjust](https://github.com/makenowjust))
- [#1576](https://github.com/makenowjust-labs/recheck/pull/1576) Update circe-core, circe-generic, ... to 0.14.15 ([@makenowjust](https://github.com/makenowjust))
- [#1582](https://github.com/makenowjust-labs/recheck/pull/1582) Update sbt-scalafix to 0.14.4 ([@makenowjust](https://github.com/makenowjust))
- [#1544](https://github.com/makenowjust-labs/recheck/pull/1544) Update sbt-ci-release to 1.11.2 ([@makenowjust](https://github.com/makenowjust))
- [#1501](https://github.com/makenowjust-labs/recheck/pull/1501) Update jest monorepo to v30 (major) ([@renovate[bot]](https://github.com/apps/renovate))
- [#1510](https://github.com/makenowjust-labs/recheck/pull/1510) Update dependency prettier to v3.6.2 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1622](https://github.com/makenowjust-labs/recheck/pull/1622) Update GH action timeout to 15 min ([@makenowjust](https://github.com/makenowjust))
- [#1625](https://github.com/makenowjust-labs/recheck/pull/1625) Update timeout and runners to build ([@makenowjust](https://github.com/makenowjust))
- [#1626](https://github.com/makenowjust-labs/recheck/pull/1626) Run the `native-build` task on a `schedule` event ([@makenowjust](https://github.com/makenowjust))
- [#1627](https://github.com/makenowjust-labs/recheck/pull/1627) Add the `--detectOpenHandles` option to run test ([@makenowjust](https://github.com/makenowjust))
- [#1628](https://github.com/makenowjust-labs/recheck/pull/1628) Enable `--forceExit` option of Jest ([@makenowjust](https://github.com/makenowjust))
- [#1629](https://github.com/makenowjust-labs/recheck/pull/1629) Unref stderr and work test on CI env correctly ([@makenowjust](https://github.com/makenowjust))
- [#1637](https://github.com/makenowjust-labs/recheck/pull/1637) Use `lerna run test` instead of `pnpm test` ([@makenowjust](https://github.com/makenowjust))
- [#1650](https://github.com/makenowjust-labs/recheck/pull/1650) Add dependencies for types explicitly ([@makenowjust](https://github.com/makenowjust))
- [#1652](https://github.com/makenowjust-labs/recheck/pull/1652) Update dependency prettier to v3.7.0 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1653](https://github.com/makenowjust-labs/recheck/pull/1653) Apply `-rewrite -new-syntax` and `-rewrite -indent` ([@makenowjust](https://github.com/makenowjust))
- [#1682](https://github.com/makenowjust-labs/recheck/pull/1682) Update icu4j to 78.2 ([@makenowjust](https://github.com/makenowjust))
- [#1913](https://github.com/makenowjust-labs/recheck/pull/1913) Update scala to 3.8.4 ([@makenowjust](https://github.com/makenowjust))
- [#1914](https://github.com/makenowjust-labs/recheck/pull/1914) Fix test on Windows CI and update CI macos version ([@makenowjust](https://github.com/makenowjust))
- [#1916](https://github.com/makenowjust-labs/recheck/pull/1916) Update website dependencies and use the workspace protocol ([@makenowjust](https://github.com/makenowjust))
- [#1917](https://github.com/makenowjust-labs/recheck/pull/1917) Update sbt to 2 and Scala to 3.10.0 ([@makenowjust](https://github.com/makenowjust))
- [#1918](https://github.com/makenowjust-labs/recheck/pull/1918) Update the copyright year to 2026 ([@makenowjust](https://github.com/makenowjust))
- [#1921](https://github.com/makenowjust-labs/recheck/pull/1921) Run the native E2E tests on Ubuntu 26.04 ([@makenowjust](https://github.com/makenowjust))
- [#1922](https://github.com/makenowjust-labs/recheck/pull/1922) Use `uri` and `License.MIT` in build.sbt ([@makenowjust](https://github.com/makenowjust))
- [#1923](https://github.com/makenowjust-labs/recheck/pull/1923) Publish to npm with trusted publishing ([@makenowjust](https://github.com/makenowjust))
- [#1924](https://github.com/makenowjust-labs/recheck/pull/1924) Fix the release version passed to lerna and skip Maven publishing of a published version ([@makenowjust](https://github.com/makenowjust))

# 4.5.0 (2025-03-02)

New Features:

- [#775](https://github.com/makenowjust-labs/recheck/pull/775) Add `cache` option to `eslint-plugin-redos` ([@makenowjust](https://github.com/makenowjust))
- [#799](https://github.com/makenowjust-labs/recheck/pull/799) Introduce `synckit` for speed-up `checkSync` ([@makenowjust](https://github.com/makenowjust))
- [#1179](https://github.com/makenowjust-labs/recheck/pull/1179) Add `recheck-macos-arm64` ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#777](https://github.com/makenowjust-labs/recheck/pull/777) Fix up cache implementation ([@makenowjust](https://github.com/makenowjust))
- [#800](https://github.com/makenowjust-labs/recheck/pull/800) Set `'conservative'` as default `cache.strategy` ([@makenowjust](https://github.com/makenowjust))
- [#805](https://github.com/makenowjust-labs/recheck/pull/805) Fix to decode `Duration` for `String` ([@makenowjust](https://github.com/makenowjust))
- [#872](https://github.com/makenowjust-labs/recheck/pull/872) Fix to work `RECHECK_SYNC_BACKEND` correctly ([@makenowjust](https://github.com/makenowjust))
- [#1175](https://github.com/makenowjust-labs/recheck/pull/1175) Update supported Node.js version ([@makenowjust](https://github.com/makenowjust))
- [#1402](https://github.com/makenowjust-labs/recheck/pull/1402) Use React v18 for website ([@makenowjust](https://github.com/makenowjust))
- [#1406](https://github.com/makenowjust-labs/recheck/pull/1406) Drop Node v18 support ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#776](https://github.com/makenowjust-labs/recheck/pull/776) Fix heading in blog articles ([@makenowjust](https://github.com/makenowjust))
- [#781](https://github.com/makenowjust-labs/recheck/pull/781) Fix OS version of scala-steward CI for `GLIBC` version problem ([@makenowjust](https://github.com/makenowjust))
- [#780](https://github.com/makenowjust-labs/recheck/pull/780) Update dependency org.scalameta:scalafmt-core_2.13 to v3.7.2 ([@renovate[bot]](https://github.com/apps/renovate))
- [#873](https://github.com/makenowjust-labs/recheck/pull/873) Fix React version to v17 ([@makenowjust](https://github.com/makenowjust))
- [#874](https://github.com/makenowjust-labs/recheck/pull/874) Drop Node `v14` support, and add Node `v20` support ([@makenowjust](https://github.com/makenowjust))
- [#1140](https://github.com/makenowjust-labs/recheck/pull/1140) Update dependency synckit to v0.9.0 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1084](https://github.com/makenowjust-labs/recheck/pull/1084) Update docusaurus monorepo to v3 (major) ([@renovate[bot]](https://github.com/apps/renovate))
- [#1177](https://github.com/makenowjust-labs/recheck/pull/1177) Update JVM to use on CI ([@makenowjust](https://github.com/makenowjust))
- [#1181](https://github.com/makenowjust-labs/recheck/pull/1181) Enable Google Analytics for website ([@makenowjust](https://github.com/makenowjust))
- [#1184](https://github.com/makenowjust-labs/recheck/pull/1184) Add `recheck-macos-arm64` to `recheck`'s `optionalDeps` ([@makenowjust](https://github.com/makenowjust))
- [#1185](https://github.com/makenowjust-labs/recheck/pull/1185) Add a test for `RECHECK_SYNC_BACKEND` env ([@makenowjust](https://github.com/makenowjust))
- [#1195](https://github.com/makenowjust-labs/recheck/pull/1195) Add `timeout-minutes` to workflow ([@makenowjust](https://github.com/makenowjust))
- [#1386](https://github.com/makenowjust-labs/recheck/pull/1386) Update Scala/Scala library/SBT plugin versions ([@makenowjust](https://github.com/makenowjust))
- [#1389](https://github.com/makenowjust-labs/recheck/pull/1389) Update JS deps ([@makenowjust](https://github.com/makenowjust))
- [#1390](https://github.com/makenowjust-labs/recheck/pull/1390) Update dependency @algolia/client-search to v5.20.3 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1391](https://github.com/makenowjust-labs/recheck/pull/1391) Update dependency lerna to v8.2.0 ([@renovate[bot]](https://github.com/apps/renovate))
- [#1395](https://github.com/makenowjust-labs/recheck/pull/1395) Use ESLint v9 ([@makenowjust](https://github.com/makenowjust))
- [#1404](https://github.com/makenowjust-labs/recheck/pull/1404) Pin react-dom version ([@makenowjust](https://github.com/makenowjust))
- [#1405](https://github.com/makenowjust-labs/recheck/pull/1405) Update copyright year 2024 -> 2025 ([@makenowjust](https://github.com/makenowjust))

# 4.4.5 (2023-02-15)

Fixes:

- [#768](https://github.com/makenowjust-labs/recheck/pull/768) Show `stderr` output of agent processes ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#767](https://github.com/makenowjust-labs/recheck/pull/767) Fix links in doc comments ([@makenowjust](https://github.com/makenowjust))

# 4.4.4 (2023-02-14)

Fixes:

- [#760](https://github.com/makenowjust-labs/recheck/pull/760) Pin the version of the CI environments for preventing GLIBC version warning ([@makenowjust](https://github.com/makenowjust))
- [#764](https://github.com/makenowjust-labs/recheck/pull/764) Remove deprecated `System.runFinalizer` call ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#761](https://github.com/makenowjust-labs/recheck/pull/761) Use `$GITHUB_OUTPUT` instead of `set-output` ([@makenowjust](https://github.com/makenowjust))
- [#753](https://github.com/makenowjust-labs/recheck/pull/753) Update circe-core, circe-generic, ... to 0.14.4 ([@makenowjust](https://github.com/makenowjust))
- [#762](https://github.com/makenowjust-labs/recheck/pull/762) Rename artifact files before release ([@makenowjust](https://github.com/makenowjust))
- [#765](https://github.com/makenowjust-labs/recheck/pull/765) Remove useless `@nowarn` annotation ([@makenowjust](https://github.com/makenowjust))

# 4.4.3 (2023-01-23)

Fixes:

- [#720](https://github.com/makenowjust-labs/recheck/pull/720) Correctly fix `esbuild` config for Node v14 ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#700](https://github.com/makenowjust-labs/recheck/pull/700) Update workflow for using coursier/setup-action ([@makenowjust](https://github.com/makenowjust))
- [#705](https://github.com/makenowjust-labs/recheck/pull/705) Update GraalVM version ([@makenowjust](https://github.com/makenowjust))
- [#711](https://github.com/makenowjust-labs/recheck/pull/711) Update copyright year 2022 -> 2023 ([@makenowjust](https://github.com/makenowjust))

# 4.4.2 (2023-01-05)

New Features:

- [#698](https://github.com/makenowjust-labs/recheck/pull/698) Add `recommended` config to the ESLint plugin ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#501](https://github.com/makenowjust-labs/recheck/pull/501) Convert duration params to integer explicitly on playground ([@makenowjust](https://github.com/makenowjust))
- [#609](https://github.com/makenowjust-labs/recheck/pull/609) Update Node.js to v18 ([@makenowjust](https://github.com/makenowjust))
- [#699](https://github.com/makenowjust-labs/recheck/pull/699) Use `action-gh-release` ([@makenowjust](https://github.com/makenowjust))

# 4.4.1 (2022-06-17)

Fixes:

- [#491](https://github.com/makenowjust-labs/recheck/pull/491) Fix `Duration` and `Parameter` decoder for missing keys and `null` ([@makenowjust](https://github.com/makenowjust))

# 4.4.0 (2022-05-17)

Changes:

- [#357](https://github.com/makenowjust-labs/recheck/pull/357) Add `Default` prefix to default parameter values ([@makenowjust](https://github.com/makenowjust))
- [#358](https://github.com/makenowjust-labs/recheck/pull/358) Sort `Parameters` names in lexicographic order ([@makenowjust](https://github.com/makenowjust))
- [#448](https://github.com/makenowjust-labs/recheck/pull/448) Allow all parameters to ESLint plugin options ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#341](https://github.com/makenowjust-labs/recheck/pull/341) Fix zero-width assertion in `automaton` checker ([@makenowjust](https://github.com/makenowjust))
- [#380](https://github.com/makenowjust-labs/recheck/pull/380) Correct to increase steps on back-reference ([@makenowjust](https://github.com/makenowjust))
- [#411](https://github.com/makenowjust-labs/recheck/pull/411) Update Scala.js to 1.10.0 ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#337](https://github.com/makenowjust-labs/recheck/pull/337) Increase timeout on `main.ts` test ([@makenowjust](https://github.com/makenowjust))
- [#343](https://github.com/makenowjust-labs/recheck/pull/343) Enable Algolia DocSearch ([@makenowjust](https://github.com/makenowjust))
- [#360](https://github.com/makenowjust-labs/recheck/pull/360) Enable log on playground ([@makenowjust](https://github.com/makenowjust))
- [#369](https://github.com/makenowjust-labs/recheck/pull/369) Fix Windows build ([@makenowjust](https://github.com/makenowjust))
- [#368](https://github.com/makenowjust-labs/recheck/pull/368) Fix log scroll ([@makenowjust](https://github.com/makenowjust))
- [#374](https://github.com/makenowjust-labs/recheck/pull/374) Format `package.json` by using https://devina.io/package-json-formatter ([@makenowjust](https://github.com/makenowjust))
- [#379](https://github.com/makenowjust-labs/recheck/pull/379) Fix `coreJVM/initialCommands` to run ([@makenowjust](https://github.com/makenowjust))

# 4.3.0 (2022-02-05)

New Features:

- [#289](https://github.com/makenowjust-labs/recheck/pull/289) Add `worker` backend to the NPM package ([@makenowjust](https://github.com/makenowjust))

Changes:

- [#283](https://github.com/makenowjust-labs/recheck/pull/283) Rename `hybrid` to `auto` ([@makenowjust](https://github.com/makenowjust))
- [#332](https://github.com/makenowjust-labs/recheck/pull/332) Rename `labo` to `labs` ([@makenowjust](https://github.com/makenowjust))

Fixes:

- [#284](https://github.com/makenowjust-labs/recheck/pull/284) Add missing field `AttackPattern#pattern` in TypeScript definition ([@makenowjust](https://github.com/makenowjust))

Misc:

- [#279](https://github.com/makenowjust-labs/recheck/pull/279) Update `CHANGELOG.md` automatically by GitHub Actions ([@makenowjust](https://github.com/makenowjust))
- [#280](https://github.com/makenowjust-labs/recheck/pull/280) Handle SBT deps by renovate correctly ([@makenowjust](https://github.com/makenowjust))
- [#281](https://github.com/makenowjust-labs/recheck/pull/281) Update scala-library, scala-reflect to 2.13.8 ([@makenowjust](https://github.com/makenowjust))
- [#282](https://github.com/makenowjust-labs/recheck/pull/282) Add note section to ESLint plugin document ([@makenowjust](https://github.com/makenowjust))
- [#286](https://github.com/makenowjust-labs/recheck/pull/286) Update `CHANGELOG.md` format ([@makenowjust](https://github.com/makenowjust))
- [#295](https://github.com/makenowjust-labs/recheck/pull/295) Renew document website powered by Docusaurus ([@makenowjust](https://github.com/makenowjust))
- [#313](https://github.com/makenowjust-labs/recheck/pull/313) Remove `mdoc` to build the document ([@makenowjust](https://github.com/makenowjust))
- [#314](https://github.com/makenowjust-labs/recheck/pull/314) Don't ignore to build website on CI test ([@makenowjust](https://github.com/makenowjust))
- [#318](https://github.com/makenowjust-labs/recheck/pull/318) Fix logo style ([@makenowjust](https://github.com/makenowjust))
- [#320](https://github.com/makenowjust-labs/recheck/pull/320) Improve documentation ([@makenowjust](https://github.com/makenowjust))

# 4.2.2 (2022-01-14)

Fixes:

- Fix `handleLine` in `Agent` for large data ([#266](https://github.com/makenowjust-labs/recheck/pull/266))
- Prefer to use `native` backend on `RECHECK_BACKEND=auto` ([#268](https://github.com/makenowjust-labs/recheck/pull/268))

# 4.2.1 (2022-01-08)

Fixes:

- Don't bundle recheck in eslint-plugin-redos ([#260](https://github.com/makenowjust-labs/recheck/pull/260))
- Use `require` directly instead of `module.require` ([#261](https://github.com/makenowjust-labs/recheck/pull/261))

# 4.2.0 (2022-01-08)

Changes:

- Split `common` package into another module `recheck-common` ([#202](https://github.com/makenowjust-labs/recheck/pull/202))
- Increase default parameter values ([#202](https://github.com/makenowjust-labs/recheck/pull/202))
- Restrict repeats contained in gene ([#202](https://github.com/makenowjust-labs/recheck/pull/202))
- Add `Parameters` as immutable version of `Config` ([#202](https://github.com/makenowjust-labs/recheck/pull/202))
- Add `accelerationMode` parameter to specify acceleration mode behavior ([#211](https://github.com/makenowjust-labs/recheck/pull/211))
- Rename default parameter constant names ([#211](https://github.com/makenowjust-labs/recheck/pull/211))
- Add the new default seeder named `StaticSeeder` ([#227](https://github.com/makenowjust-labs/recheck/pull/227))
- Decrease some parameters default values ([#227](https://github.com/makenowjust-labs/recheck/pull/227))
- Improve repetition count estimation ([#227](https://github.com/makenowjust-labs/recheck/pull/227))
- Use JavaScript style representation for `AttackPattern#toString` ([#229](https://github.com/makenowjust-labs/recheck/pull/229))
- Apply look-ahead optimization to VM ([#233](https://github.com/makenowjust-labs/recheck/pull/233))
- Add recall validation ([#234](https://github.com/makenowjust-labs/recheck/pull/234))
- Simplify automaton without input terminator distinction ([#240](https://github.com/makenowjust-labs/recheck/pull/240))
- Add `recheck-jar` package ([#248](https://github.com/makenowjust-labs/recheck/pull/248))
- Improve `StaticSeeding.simplify` against look-around near by repeat ([#255](https://github.com/makenowjust-labs/recheck/pull/255))

Fixes:

- Fix semaphore usage in test ([#230](https://github.com/makenowjust-labs/recheck/pull/230))
- Fix `sbt` file issues ([#231](https://github.com/makenowjust-labs/recheck/pull/231))
- Check integer overflow on matching steps ([#232](https://github.com/makenowjust-labs/recheck/pull/232))
- Fix loop detection in `StaticSeeder` ([#235](https://github.com/makenowjust-labs/recheck/pull/235))
- Returns iterator in `FuzzChecker`  ([#236](https://github.com/makenowjust-labs/recheck/pull/236))
- Rewrite `recheck` package implementation ([#248](https://github.com/makenowjust-labs/recheck/pull/248))
- Add `recheck` package test ([#248](https://github.com/makenowjust-labs/recheck/pull/248))
- Optimize alphabet construction ([#258](https://github.com/makenowjust-labs/recheck/pull/258))

# 4.1.1 (2021-12-04)

Fixes:

- Add `index.d.ts` file to the package ([#184](https://github.com/makenowjust-labs/recheck/pull/184))
- Fix `optionalDependencies` in `recheck` package ([#185](https://github.com/makenowjust-labs/recheck/pull/185))

# 4.1.0 (2021-12-04)

Changes:

- Add `checkSync` function to NPM package ([#156](https://github.com/makenowjust-labs/recheck/pull/156))
- Add `eslint-plugin-redos` package ([#160](https://github.com/makenowjust-labs/recheck/pull/160))

Fixes:

- Set default value to check config ([#143](https://github.com/makenowjust-labs/recheck/issues/143))
- Rewrite `recheck` package in TypeScript ([#149](https://github.com/makenowjust-labs/recheck/pull/149))
- Call `subprocess.ref()`/`unref()` correctly ([#181](https://github.com/makenowjust-labs/recheck/pull/181))

# 4.0.2 (2021-11-23)

A test release. (Second)

# 4.0.1 (2021-11-23)

A test release.

# 4.0.0 (2021-11-23)

Changes:

- Move unicode related types into new `recheck-unicode` module ([#77](https://github.com/makenowjust-labs/recheck/pull/77))
- Move `RegExp` parser into new `recheck-parse` module ([#78](https://github.com/makenowjust-labs/recheck/pull/78))
- Move JS binding into new `recheck-js` module ([#79](https://github.com/makenowjust-labs/recheck/pull/79))
- Add `recheck` CLI ([#83](https://github.com/makenowjust-labs/recheck/pull/83))
- Build `recheck` CLI by using Graal `native-image`
- Move circe codes into `recheck-codec` module ([#91](https://github.com/makenowjust-labs/recheck/pull/91))
- Rename `recheck` module to `recheck-core` ([#92](https://github.com/makenowjust-labs/recheck/pull/92))
- Add `ErrorKind.Cancel` for canceled execution ([#93](https://github.com/makenowjust-labs/recheck/pull/93))
- Rename `EpsNFABuilder.compile` to `.build` ([#94](https://github.com/makenowjust-labs/recheck/pull/94))
- Improve AST node structure ([#138](https://github.com/makenowjust-labs/recheck/pull/138))
- Rename `batch` subcommand to `agent` ([#139](https://github.com/makenowjust-labs/recheck/pull/139))
- Add `recheck-${os}-${cpu}` packages to distribute binaries ([#141](https://github.com/makenowjust-labs/recheck/pull/139))
- Rename `@makenowjust-labs/recheck` package to `recheck` ([#141](https://github.com/makenowjust-labs/recheck/pull/139))

Fixes:

- Update `sourcecode` to 0.2.7 ([#72](https://github.com/makenowjust-labs/recheck/pull/72))
- Update Scala version to 2.13.6
- Run `recheck batch` requests in asynchronous ([#89](https://github.com/makenowjust-labs/recheck/pull/89))
- Update Scala version tp 2.13.7

# 3.1.0 (2021-05-14)

Changes:

- Remove `isLineTerminator` and `isWord` flags from `IChar`
- Simplify `UString` implementation as `String` wrapper
- Send coverage to Codecov
- Rename `EpsNFACompiler` to `EpsNFABuilder`

Fixes:

- Fix nested look-around assertion behavior correctly
- Improve code coverage
- Refactor `EpsNFABuilder` by using a class.

# 3.0.0 (2021-04-14)

Changes:

- Add a new VM implementation for fuzzing :tada:
  - acceleration mode & opt-in analysis

# 2.1.0 (2021-02-08)

Changes:

- Add `loc` to RegExp AST nodes
- Add `hotspot` information to `Diagnostics`

# 2.0.2 (2021-02-04)

Fixes:

- Update the website
- Add ES module build to JS package

# 2.0.1 (2021-02-01)

Fixes:

- Upload JavaScript file correctly

# 2.0.0 (2021-02-01)

Changes:

- Use consuming steps instead of VM execution steps in fuzzing
- Add cancellable `Context`
- Refactor `Diagnostics`
- Rename the project name `redos` to `recheck`

# 1.2.0 (2021-01-02)

Changes:

- Drop `max` from `FString.Repeat`
- Rename the module name `redos-core` to `redos`
- Update Scala to 2.13.4
- Rename `MultiNFA` to `NFAwLA`

Fixes:

- Fix ε-loop elimination

# 1.1.2 (2020-12-04)

Fixes:

- Insert timeout checks more and more
- Improve some tests

# 1.1.1 (2020-11-24)

Changes:

- Add `used` checker information to `Diagnostics`

Fixes:

- Update default parameters
- Optimize the automaton based checker implementation

# 1.1.0 (2020-11-20)

Changes:

- Add `maxDegree` parameter

Fixes:

- Optimize VM implementation
- Improve attack string construction strategy

# 1.0.1 (2020-11-19)

Fixes:

- Handle timeout error in `ReDoS.check` correctly.

# 1.0.0 (2020-11-19)

Changes:

- Move `Compiler` to `automaton` package.
- Move `unicode` package to `data` package.
- Add backtrack based RegExp VM.
- Add fuzz checker.
- Add hybrid checker.

Fixes:

- Fix conversion from repeat pattern `a{n,m}` to ε-NFA correctly.
- Remove duplicated canonicalization of word escape class on `ignore-case`.

# 0.2.0 (2020-11-01)

Changes:

- Move `Checker`, `Complexity` and `Witness` into `automaton` package.
- Add `Diagnostics`.
- Use `Vector` instead for performance.
- Improve `package.json` contents.

Fixes:

- Refactor `EpsNFA.Assertion#accept`.

# 0.1.1 (2020-10-27)

Changes:

- Fix ε-elimination behavior with an assertion.
- Fix `IChar.Word` range.
- Add TypeScript definition file to NPM package.

# 0.1.0 (2020-10-27)

An initial release.
