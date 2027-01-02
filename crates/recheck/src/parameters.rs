// This file is generated from `schema/parameters.schema.yaml` by `cargo run -p parameters-gen`.

use std::collections::BTreeMap;
use std::time::Duration;

use serde::{Deserialize, Serialize};

use crate::codec;

/// Parameters is the set of the parameters of the analysis.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Parameters {
    /// The ratio of the hits to the lookups of the memoization table under which a run of the VM stops the acceleration.
    ///
    /// A run looks up the table again and again, and it stops memoizing when the hits are fewer than this ratio of the lookups so far.
    /// With `0`, it never stops.
    pub acceleration_hit_ratio: f64,

    /// The acceleration mode of the fuzzing.
    ///
    /// - `auto` turns it on as `on` does, but a run of a pattern that has back-references or conditionals, or rejects an empty match (e.g. `(*NOTEMPTY)`), turns it on only once it repeats too much work, unless the run confirms an attack string.
    /// - `on` turns it on, unless the pattern has backtracking control verbs (e.g. `(*PRUNE)`) or non-atomic look-arounds (e.g. `(?*...)`), which memoization does not follow.
    /// - `off` turns it off.
    pub acceleration_mode: AccelerationMode,

    /// The character that stands for a set of characters in an attack string.
    ///
    /// - `pretty` is a character that looks good in an attack string, outside Latin-1 (U+0000 to U+00FF) if the set has one.
    ///   It is the first one that the set has of `あ`, `α`, `Ω`, `字`, `０`, `、`, `∆` and the ideographic space, or else the smallest letter, number, punctuation or symbol outside Latin-1, the smallest character outside Latin-1, the smallest printable ASCII character, or the smallest character.
    /// - `non-latin1` is the smallest character outside Latin-1, or the smallest one if the set has none.
    /// - `smallest` is the smallest character.
    ///
    /// An engine may optimize the matching against a string of only Latin-1 characters (e.g. V8), so an attack string with another character is more likely to work there.
    pub alphabet_representative: AlphabetRepresentative,

    /// The upper limit of the VM's steps when the fuzz checker runs an attack string of polynomial growth.
    ///
    /// A step is a character that the VM reads, including each character that a back-reference compares.
    /// The fuzz checker also sizes the attack string to reach this number of steps.
    pub attack_limit: i32,

    /// The characteristics of an attack string that tell an attack from a refuted one.
    ///
    /// An attack with the same complexity, hotspots and characteristics as a refuted one is not run on the runtime, unless only the refuted one lacks the literals that every match needs in order, or enough characters around them.
    /// An engine may refute an attack and confirm another that differs only in its characters (e.g. V8, which is faster on a string of only Latin-1 characters).
    /// Finer characteristics tell more attacks apart, and more of them are run on the runtime.
    ///
    /// - `none` is no characteristics.
    /// - `latin1` is whether the string has a character outside Latin-1 (U+0000 to U+00FF).
    /// - `char-class` is the sets of characters of the pattern that the characters of the string belong to, where the pattern divides all the characters into the sets that its parts read alike, without the sets of its literal characters.
    /// - `alphabet` is those sets with the ones of the literal characters.
    pub attack_string_characteristics: AttackStringCharacteristics,

    /// The upper limit of matching time on the attack.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub attack_timeout: Option<Duration>,

    /// The ratio to the bounded width of the pattern of the length of the repeated parts beyond which the fuzz checker confirms an attack string.
    ///
    /// The bounded width of a pattern is the largest width of what it matches when each repetition without the largest count iterates the least times.
    /// The fuzz checker confirms the growth of the steps of an attack string on a repeat count whose repeated parts are longer than the bounded width times this ratio.
    /// It also takes the steps of the shorter strings as bounded by this length, when it skips the fuzzing of a pattern whose steps grow linearly beyond the counts of its repetitions.
    pub bounded_width_ratio: f64,

    /// The checker to use.
    ///
    /// - `auto` uses the automaton checker if it can decide the complexity, and the fuzz checker otherwise (see [How a Check Works](https://makenowjust-labs.github.io/recheck/docs/internals/how-a-check-works#choosing-the-checker)).
    /// - `fuzz` uses only the fuzz checker, which looks for an attack string by running the matching.
    /// - `automaton` uses only the automaton checker, which is based on automata theory.
    pub checker: Checker,

    /// The number of crossovers on each generation.
    pub crossover_size: i32,

    /// The regular expression dialect of the pattern, with its settings.
    ///
    /// It is the name of the dialect, which takes the default settings, or an object of the name and the settings (e.g. `"python"` or `{ "name": "python", "type": "bytes" }`).
    /// The flags are the dialect's own flag letters.
    /// See [Dialects](https://makenowjust-labs.github.io/recheck/docs/dialects) for the dialects and their settings.
    pub dialect: DialectSettings,

    /// The upper limit of the VM's steps on dynamic seeding.
    ///
    /// Dynamic seeding adds seed strings when static seeding makes fewer than [`max_initial_generation_size`](Self::max_initial_generation_size).
    pub dynamic_seeding_limit: i32,

    /// The upper limit of matching time on dynamic seeding.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub dynamic_seeding_timeout: Option<Duration>,

    /// The upper limit of the VM's steps when the fuzz checker runs an attack string of exponential growth.
    ///
    /// It is smaller than [`attack_limit`](Self::attack_limit), since the engines take more time for a step on such a short string.
    pub exponential_attack_limit: i32,

    /// The upper limit of the VM's steps when the fuzz checker runs a gene string on incubation.
    ///
    /// Static seeding also sizes its seed strings to reach this number of steps.
    pub incubation_limit: i32,

    /// The upper limit of matching time on incubation.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub incubation_timeout: Option<Duration>,

    /// The maximum number of attack candidates, the strings whose steps grow more than linearly as they repeat, that each generation collects on fuzzing before the attacks. The ones repeating the same parts count as one.
    pub max_attack_candidates: i32,

    /// The maximum length of the attack string on fuzzing.
    pub max_attack_string_size: i32,

    /// The maximum number of strings that the groups referred by back-references match together, up to which the automaton checker expands the back-references.
    ///
    /// With more strings, or back-references that it does not expand, the automaton checker bounds the complexity from above, and the fuzz checker decides it (see [How a Check Works](https://makenowjust-labs.github.io/recheck/docs/internals/how-a-check-works)).
    pub max_back_reference_strings: i32,

    /// The maximum number of rounds in which the fuzz checker boosts an attack candidate.
    ///
    /// In each round, it adds a character or a repetition of a character to the string of the steepest candidate, and it goes on from the one whose steps grow steeper.
    /// It also adds characters to the string of a failed attack in the same way, to reach the limit of the steps with a fixed string.
    /// With `0`, it attacks with the candidates as they are.
    pub max_boost_rounds: i32,

    /// The maximum size of the DFA up to which the automaton checker is used.
    #[serde(rename = "maxDFASize")]
    pub max_dfa_size: i32,

    /// The maximum degree to be considered in fuzzing.
    pub max_degree: i32,

    /// The maximum number of iterations of the VM for extending the string of a failed attack.
    ///
    /// It limits the total of all the runs for one failed attack, and the fuzz checker goes on to the next candidate when they exceed it.
    /// Unlike a limit on the steps, it also limits the time, since the acceleration counts many steps without running them.
    #[serde(rename = "maxExtensionVMIteration")]
    pub max_extension_vm_iteration: i32,

    /// The maximum number of degrees above [`max_degree`](Self::max_degree) that the fuzz checker tells from the exponential growth.
    ///
    /// The fuzz checker runs a string on consecutive repeat counts, and it takes the growth of the steps for a polynomial up to the degree of [`max_degree`](Self::max_degree) plus this value, or else for the exponential one.
    pub max_extra_degree: i32,

    /// The maximum length of the gene string on fuzzing.
    pub max_gene_string_size: i32,

    /// The maximum size of each generation on fuzzing.
    pub max_generation_size: i32,

    /// The maximum bounded width of the pattern up to which the fuzz checker measures the growth of a gene string beyond the bounded width on incubation.
    ///
    /// The bounded width of a pattern is the largest width of what it matches when each repetition without the largest count iterates the least times.
    /// The steps of a string grow as on an attack string only when its repeated parts are longer than the bounded width, which takes long to run for a large one.
    pub max_incubation_bounded_width: i32,

    /// The maximum size of the initial generation on fuzzing.
    pub max_initial_generation_size: i32,

    /// The maximum number of fuzzing iterations.
    pub max_iteration: i32,

    /// The maximum size of the NFA up to which the automaton checker is used, and that of the NFA on static seeding.
    #[serde(rename = "maxNFASize")]
    pub max_nfa_size: i32,

    /// The maximum size of the pattern up to which the automaton checker is used.
    pub max_pattern_size: i32,

    /// The maximum number of the characters of a run of literal characters in the pattern that tell an attack from a refuted one.
    ///
    /// An attack with the same complexity and hotspots as a refuted one is not run on the runtime.
    /// There, a run of literal characters (e.g. `edit_profile`) counts by its characters read first up to this number, so the attacks that differ only in the rest of the run are the same.
    /// A larger number tells more attacks apart, and more of them are run on the runtime.
    /// An engine may refute an attack that reads the first character of a run only, and confirm another that reads more (e.g. V8).
    pub max_refuted_attack_part_size: i32,

    /// The maximum number of attacks that the runtime attacks refute.
    ///
    /// When the runtime attacks refute this many attacks, the checking stops, and the result is `unknown` with the `runtime-attacks-refuted` error.
    /// With the `auto` checker, when it happens while the fuzz checker looks for another attack after the refuted attacks of the automaton checker, the result is `safe` by the automaton checker.
    /// Before that, the refuted exponential attacks on nested repetitions run again with longer strings, beyond this number (see [Refuted Attacks](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#refuted-attacks)).
    pub max_refuted_attacks: i32,

    /// The maximum sum of the repeat counts of the quantifiers up to which the automaton checker is used.
    pub max_repeat_count: i32,

    /// The maximum length of the attack string in the diagnostics, which the runtime attack runs.
    ///
    /// An attack whose string is longer even without its repetitions is left out, and the diagnostics have the `attack-string-too-long` warning.
    pub max_runtime_attack_string_size: i32,

    /// The maximum sum of the repeat counts of the repetition quantifiers on static seeding.
    pub max_simple_repeat_count: i32,

    /// The number of mutations on each generation.
    pub mutation_size: i32,

    /// The PRNG seed number.
    pub random_seed: i64,

    /// The upper limit of matching time on an attack string of the fuzz checker while the repair scores the edits, instead of [`attack_timeout`](Self::attack_timeout).
    ///
    /// An attack string that runs over it is an attack, as for [`attack_timeout`](Self::attack_timeout), so a shorter one only ends the run sooner.
    /// The repair checks its result with [`attack_timeout`](Self::attack_timeout) (see [Repair](https://makenowjust-labs.github.io/recheck/docs/repair)).
    /// In TypeScript, it is in milliseconds.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub repair_attack_timeout: Option<Duration>,

    /// The upper limit of repairing time, instead of `timeout`.
    ///
    /// When it is exceeded before the repair finds a better RegExp, the result is `unknown` with the `timeout` error, and after it, the result is the best one so far (see [Repair](https://makenowjust-labs.github.io/recheck/docs/repair)).
    /// It has no limit if it is infinite in Scala, `null` in TypeScript or `None` in Rust.
    /// In TypeScript, it is in milliseconds.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub repair_timeout: Option<Duration>,

    /// Whether to verify the attack strings by the runtime attack.
    ///
    /// The runtime attack runs the attack string on the real engine of the dialect (see [Runtime-Attack Verification](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification)).
    /// An attack string that the engine matches within [`runtime_attack_timeout`](Self::runtime_attack_timeout) is refuted: it is recorded in `refutedAttacks` of the diagnostics, and the checking goes on.
    /// Where the runtime cannot run (e.g. with the `pure` backend of the JavaScript library), the result is `unknown` with the `unexpected` error when there is an attack string to verify.
    pub runtime_attack: bool,

    /// The command lines of the runtimes of the runtime attack, by the names of the dialects.
    ///
    /// The command line of a dialect replaces the command of its runtime (see [Runtime-Attack Verification](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#runtime-command)).
    /// The shell runs it, so it must not come from an untrusted source.
    /// In the browser, it is the URL of a WASI build of the runtime instead (see [Browser](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#browser)).
    pub runtime_attack_command: BTreeMap<String, String>,

    /// The upper limit of the time to compile the program of the runtime attack.
    ///
    /// Some dialects compile the program before running it (e.g. `java` and `dotnet`), after the command printing the version of the runtime (see [Runtime-Attack Verification](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#runtime-command)).
    /// In the browser, `recheck` downloads and compiles the [WASI build](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#browser) of the runtime instead.
    /// This time limits them, which do not count toward `timeout`.
    /// Exceeding this time makes the result `unknown` with the `unexpected` error.
    /// It has no limit if it is infinite in Scala, `null` in TypeScript or `None` in Rust.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub runtime_attack_compile_timeout: Option<Duration>,

    /// The number of steps that the attack string in the diagnostics is sized for.
    ///
    /// It is not a limit of the VM.
    /// The repeat count of the attack string, which the runtime attack runs, is chosen so that a backtracking matcher reads about this many characters, counted as the VM counts its steps (see [`attack_limit`](Self::attack_limit)).
    pub runtime_attack_limit: i32,

    /// The upper limit of matching time on the runtime attack.
    ///
    /// The default is only a guide, so set it for the environment that runs the checks (see [Runtime-Attack Verification](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#timeout)).
    /// With a time that is too long, an effective attack finishes within it and is refuted.
    /// With one that is too short, an attack that the engine handles fast is confirmed.
    /// The time is also bounded by the time left of `timeout`.
    /// It has no limit of its own if it is infinite in Scala, `null` in TypeScript or `None` in Rust.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub runtime_attack_timeout: Option<Duration>,

    /// The upper limit of checking time.
    ///
    /// When it is exceeded, the result is `unknown` with the `timeout` error.
    /// It has no limit if it is infinite in Scala, `null` in TypeScript or `None` in Rust.
    /// The time starts when the check starts, not while the check waits in a queue.
    /// The compilation of the program of a runtime attack does not count, and [`runtime_attack_compile_timeout`](Self::runtime_attack_compile_timeout) limits it instead (see [Runtime-Attack Verification](https://makenowjust-labs.github.io/recheck/docs/diagnostics/runtime-attack-verification#runtime-command)).
    /// In TypeScript, it is in milliseconds.
    ///
    /// `None` is infinite.
    #[serde(serialize_with = "codec::serialize_duration")]
    pub timeout: Option<Duration>,
}

impl Default for Parameters {
    fn default() -> Self {
        Self {
            acceleration_hit_ratio: 0.01,
            acceleration_mode: AccelerationMode::default(),
            alphabet_representative: AlphabetRepresentative::default(),
            attack_limit: 1500000000,
            attack_string_characteristics: AttackStringCharacteristics::default(),
            attack_timeout: Some(Duration::from_millis(1000)),
            bounded_width_ratio: 2.0,
            checker: Checker::default(),
            crossover_size: 25,
            dialect: DialectSettings::default(),
            dynamic_seeding_limit: 1000,
            dynamic_seeding_timeout: Some(Duration::from_millis(100)),
            exponential_attack_limit: 50000000,
            incubation_limit: 25000,
            incubation_timeout: Some(Duration::from_millis(250)),
            max_attack_candidates: 8,
            max_attack_string_size: 300000,
            max_back_reference_strings: 100,
            max_boost_rounds: 10,
            max_dfa_size: 20000,
            max_degree: 4,
            max_extension_vm_iteration: 20000000,
            max_extra_degree: 3,
            max_gene_string_size: 2400,
            max_generation_size: 100,
            max_incubation_bounded_width: 256,
            max_initial_generation_size: 500,
            max_iteration: 10,
            max_nfa_size: 70000,
            max_pattern_size: 1500,
            max_refuted_attack_part_size: 3,
            max_refuted_attacks: 10,
            max_repeat_count: 25,
            max_runtime_attack_string_size: 300000,
            max_simple_repeat_count: 100,
            mutation_size: 50,
            random_seed: 0,
            repair_attack_timeout: Some(Duration::from_millis(100)),
            repair_timeout: Some(Duration::from_millis(30000)),
            runtime_attack: false,
            runtime_attack_command: BTreeMap::new(),
            runtime_attack_compile_timeout: Some(Duration::from_millis(60000)),
            runtime_attack_limit: 1500000000,
            runtime_attack_timeout: Some(Duration::from_millis(1000)),
            timeout: Some(Duration::from_millis(10000)),
        }
    }
}

/// A dialect with its settings, which is the `dialect` parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "name")]
#[non_exhaustive]
pub enum DialectSettings {
    #[serde(rename = "javascript")]
    JavaScript(JavaScriptSettings),
    #[serde(rename = "java")]
    Java(JavaSettings),
    #[serde(rename = "dotnet")]
    DotNet(DotNetSettings),
    #[serde(rename = "pcre")]
    Pcre(PcreSettings),
    #[serde(rename = "python")]
    Python(PythonSettings),
    #[serde(rename = "python-regex")]
    PythonRegex(PythonRegexSettings),
    #[serde(rename = "ruby")]
    Ruby(RubySettings),
    #[serde(rename = "perl")]
    Perl(PerlSettings),
    #[serde(rename = "icu")]
    Icu(IcuSettings),
    #[serde(rename = "boost-regex")]
    BoostRegex(BoostRegexSettings),
}

impl Default for DialectSettings {
    fn default() -> Self {
        Self::JavaScript(JavaScriptSettings::default())
    }
}

/// The settings of the `javascript` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct JavaScriptSettings {
    pub usage: JavaScriptUsage,
}

/// The settings of the `java` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct JavaSettings {
    pub usage: JavaUsage,
}

/// The settings of the `dotnet` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct DotNetSettings {
    pub usage: DotNetUsage,
}

/// The settings of the `pcre` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct PcreSettings {
    pub usage: PcreUsage,
}

/// The settings of the `python` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct PythonSettings {
    pub r#type: PythonType,
    pub usage: PythonUsage,
}

/// The settings of the `python-regex` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct PythonRegexSettings {
    pub r#type: PythonType,
    pub usage: PythonUsage,
}

/// The settings of the `ruby` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct RubySettings {
    pub encoding: RubyEncoding,
    pub usage: RubyUsage,
}

/// The settings of the `perl` dialect.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct PerlSettings {
    pub utf8: bool,
    pub source: PerlSource,
    pub usage: PerlUsage,
}

impl Default for PerlSettings {
    fn default() -> Self {
        Self {
            utf8: true,
            source: PerlSource::default(),
            usage: PerlUsage::default(),
        }
    }
}

/// The settings of the `icu` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct IcuSettings {
    pub usage: IcuUsage,
}

/// The settings of the `boost-regex` dialect.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct BoostRegexSettings {
    pub r#type: BoostRegexType,
    pub usage: BoostRegexUsage,
}

/// The dialect in the diagnostics, with every setting of the dialect other than `usage`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "name")]
#[non_exhaustive]
pub enum Dialect {
    #[serde(rename = "javascript")]
    JavaScript,
    #[serde(rename = "java")]
    Java,
    #[serde(rename = "dotnet")]
    DotNet,
    #[serde(rename = "pcre")]
    Pcre,
    #[serde(rename = "python")]
    Python { r#type: PythonType },
    #[serde(rename = "python-regex")]
    PythonRegex { r#type: PythonType },
    #[serde(rename = "ruby")]
    Ruby { encoding: RubyEncoding },
    #[serde(rename = "perl")]
    Perl { utf8: bool, source: PerlSource },
    #[serde(rename = "icu")]
    Icu,
    #[serde(rename = "boost-regex")]
    BoostRegex { r#type: BoostRegexType },
}

/// A value of [`Parameters::acceleration_mode`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum AccelerationMode {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "on")]
    On,
    #[serde(rename = "off")]
    Off,
}

/// A value of [`Parameters::alphabet_representative`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum AlphabetRepresentative {
    #[default]
    #[serde(rename = "pretty")]
    Pretty,
    #[serde(rename = "non-latin1")]
    NonLatin1,
    #[serde(rename = "smallest")]
    Smallest,
}

/// A value of [`Parameters::attack_string_characteristics`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum AttackStringCharacteristics {
    #[serde(rename = "none")]
    None,
    #[default]
    #[serde(rename = "latin1")]
    Latin1,
    #[serde(rename = "char-class")]
    CharClass,
    #[serde(rename = "alphabet")]
    Alphabet,
}

/// A value of [`Parameters::checker`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum Checker {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "fuzz")]
    Fuzz,
    #[serde(rename = "automaton")]
    Automaton,
}

/// A value of [`JavaScriptSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum JavaScriptUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "match-loop")]
    MatchLoop,
}

/// A value of [`JavaSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum JavaUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "prefix-match")]
    PrefixMatch,
    #[serde(rename = "full-match")]
    FullMatch,
    #[serde(rename = "match-loop")]
    MatchLoop,
    #[serde(rename = "contiguous-match-loop")]
    ContiguousMatchLoop,
}

/// A value of [`DotNetSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum DotNetUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "match-loop")]
    MatchLoop,
}

/// A value of [`PcreSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum PcreUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "match-loop")]
    MatchLoop,
}

/// A value of [`PythonSettings::type`] and [`PythonRegexSettings::type`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum PythonType {
    #[default]
    #[serde(rename = "str")]
    Str,
    #[serde(rename = "bytes")]
    Bytes,
}

/// A value of [`PythonSettings::usage`] and [`PythonRegexSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum PythonUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "prefix-match")]
    PrefixMatch,
    #[serde(rename = "full-match")]
    FullMatch,
    #[serde(rename = "match-loop")]
    MatchLoop,
    #[serde(rename = "contiguous-match-loop")]
    ContiguousMatchLoop,
}

/// A value of [`RubySettings::encoding`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum RubyEncoding {
    #[default]
    #[serde(rename = "UTF-8")]
    Utf8,
    #[serde(rename = "ASCII-8BIT")]
    Ascii8bit,
}

/// A value of [`RubySettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum RubyUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "prefix-match")]
    PrefixMatch,
    #[serde(rename = "match-loop")]
    MatchLoop,
    #[serde(rename = "contiguous-match-loop")]
    ContiguousMatchLoop,
}

/// A value of [`PerlSettings::source`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum PerlSource {
    #[default]
    #[serde(rename = "literal")]
    Literal,
    #[serde(rename = "string")]
    String,
}

/// A value of [`PerlSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum PerlUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "match-loop")]
    MatchLoop,
}

/// A value of [`IcuSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum IcuUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "prefix-match")]
    PrefixMatch,
    #[serde(rename = "full-match")]
    FullMatch,
    #[serde(rename = "match-loop")]
    MatchLoop,
    #[serde(rename = "contiguous-match-loop")]
    ContiguousMatchLoop,
}

/// A value of [`BoostRegexSettings::type`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum BoostRegexType {
    #[default]
    #[serde(rename = "char")]
    Char,
    #[serde(rename = "u32regex")]
    U32regex,
}

/// A value of [`BoostRegexSettings::usage`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[non_exhaustive]
pub enum BoostRegexUsage {
    #[default]
    #[serde(rename = "auto")]
    Auto,
    #[serde(rename = "match")]
    Match,
    #[serde(rename = "prefix-match")]
    PrefixMatch,
    #[serde(rename = "full-match")]
    FullMatch,
    #[serde(rename = "match-loop")]
    MatchLoop,
    #[serde(rename = "contiguous-match-loop")]
    ContiguousMatchLoop,
}
