//! Generates `recheck/src/parameters.rs` from `schema/parameters.schema.yaml`.

use std::fmt::Write;
use std::fs;
use std::path::PathBuf;

use indexmap::IndexMap;
use serde::Deserialize;
use serde_yaml_ng::Value;

const WEBSITE: &str = "https://makenowjust-labs.github.io/recheck";

#[derive(Deserialize)]
struct Schema {
    description: String,
    properties: IndexMap<String, Property>,
}

/// A parameter, or a setting of a dialect.
#[derive(Deserialize)]
struct Property {
    #[serde(default)]
    description: String,
    r#enum: Option<Vec<String>>,
    #[serde(rename = "oneOf", default)]
    one_of: Vec<Variant>,
    default: Option<Value>,
    #[serde(rename = "x-scala-type", default)]
    scala_type: String,
    #[serde(rename = "x-unit")]
    unit: Option<String>,
    #[serde(rename = "x-exclude", default)]
    exclude: Vec<String>,
}

/// An alternative of the `dialect` parameter: the names of the dialects, or a dialect with its settings.
#[derive(Deserialize)]
struct Variant {
    #[serde(rename = "x-scala-type")]
    scala_type: Option<String>,
    #[serde(default)]
    properties: IndexMap<String, Value>,
}

struct Dialect {
    name: String,
    variant: String,
    settings: Vec<(String, Property)>,
}

struct Enum {
    name: String,
    users: Vec<String>,
    values: Vec<String>,
    default: String,
}

fn main() {
    fs::write(output_path(), generate()).unwrap();
}

fn output_path() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../recheck/src/parameters.rs")
}

fn generate() -> String {
    let path =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../schema/parameters.schema.yaml");
    let schema: Schema = serde_yaml_ng::from_str(&fs::read_to_string(path).unwrap()).unwrap();
    let parameters: Vec<(&String, &Property)> = schema
        .properties
        .iter()
        .filter(|(_, property)| !property.exclude.iter().any(|target| target == "rust"))
        .collect();
    let dialects = dialects_of(&schema.properties["dialect"]);

    let mut out = String::from(
        "// This file is generated from `schema/parameters.schema.yaml` by `cargo run -p parameters-gen`.\n\n\
         use std::collections::BTreeMap;\nuse std::time::Duration;\n\n\
         use serde::{Deserialize, Serialize};\n\nuse crate::codec;\n",
    );
    write_parameters(&mut out, &schema, &parameters);
    write_dialects(&mut out, &schema, &dialects);
    for e in enums_of(&parameters, &dialects) {
        write_enum(&mut out, &e);
    }
    out
}

fn dialects_of(dialect: &Property) -> Vec<Dialect> {
    dialect
        .one_of
        .iter()
        .filter_map(|variant| {
            let scala_type = variant.scala_type.as_ref()?;
            let settings = variant
                .properties
                .iter()
                .filter(|(key, _)| *key != "name")
                .map(|(key, setting)| {
                    (
                        key.clone(),
                        serde_yaml_ng::from_value(setting.clone()).unwrap(),
                    )
                })
                .collect();
            Some(Dialect {
                name: string(&variant.properties["name"]["const"]),
                variant: type_name(scala_type),
                settings,
            })
        })
        .collect()
}

/// Collects the enums of the parameters and the settings, where the dialects may share the one of a setting.
fn enums_of(parameters: &[(&String, &Property)], dialects: &[Dialect]) -> Vec<Enum> {
    let mut enums: IndexMap<String, Enum> = IndexMap::new();
    let mut add = |user: String, property: &Property| {
        let Some(values) = &property.r#enum else {
            return;
        };
        let name = type_name(&property.scala_type);
        let default = string(property.default.as_ref().unwrap());
        let entry = enums.entry(name.clone()).or_insert_with(|| Enum {
            name,
            users: vec![],
            values: values.clone(),
            default: default.clone(),
        });
        assert!(
            entry.values == *values && entry.default == default,
            "{} has different values or defaults",
            entry.name
        );
        entry.users.push(user);
    };
    for (name, property) in parameters {
        add(format!("Parameters::{}", snake_case(name)), property);
    }
    for dialect in dialects {
        for (key, setting) in &dialect.settings {
            add(format!("{}Settings::{key}", dialect.variant), setting);
        }
    }
    enums.into_values().collect()
}

fn write_parameters(out: &mut String, schema: &Schema, parameters: &[(&String, &Property)]) {
    write!(
        out,
        "\n/// {}\n#[derive(Clone, Debug, PartialEq, Serialize)]\n#[serde(rename_all = \"camelCase\")]\npub struct Parameters {{\n",
        schema.description
    )
    .unwrap();
    for (i, (name, property)) in parameters.iter().enumerate() {
        if i > 0 {
            out.push('\n');
        }
        write_doc(out, &description_of(schema, property), "    ");
        let field = snake_case(name);
        if camel_case(&field) != **name {
            writeln!(out, "    #[serde(rename = \"{name}\")]").unwrap();
        }
        if property.unit.is_some() {
            writeln!(
                out,
                "    #[serde(serialize_with = \"codec::serialize_duration\")]"
            )
            .unwrap();
        }
        writeln!(out, "    pub {field}: {},", rust_type(name, property)).unwrap();
    }
    out.push_str(
        "}\n\nimpl Default for Parameters {\n    fn default() -> Self {\n        Self {\n",
    );
    for (name, property) in parameters {
        writeln!(
            out,
            "            {}: {},",
            snake_case(name),
            default_of(name, property)
        )
        .unwrap();
    }
    out.push_str("        }\n    }\n}\n");
}

fn write_dialects(out: &mut String, schema: &Schema, dialects: &[Dialect]) {
    let default = string(schema.properties["dialect"].default.as_ref().unwrap());

    out.push_str(
        "\n/// A dialect with its settings, which is the `dialect` parameter.\n\
         #[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]\n#[serde(tag = \"name\")]\n#[non_exhaustive]\npub enum DialectSettings {\n",
    );
    for Dialect { name, variant, .. } in dialects {
        writeln!(
            out,
            "    #[serde(rename = \"{name}\")]\n    {variant}({variant}Settings),"
        )
        .unwrap();
    }
    let default = &dialects.iter().find(|d| d.name == default).unwrap().variant;
    write!(
        out,
        "}}\n\nimpl Default for DialectSettings {{\n    fn default() -> Self {{\n        Self::{default}({default}Settings::default())\n    }}\n}}\n"
    )
    .unwrap();

    for dialect in dialects {
        write_settings(out, dialect);
    }

    out.push_str(
        "\n/// The dialect in the diagnostics, with every setting of the dialect other than `usage`.\n\
         #[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]\n#[serde(tag = \"name\")]\n#[non_exhaustive]\npub enum Dialect {\n",
    );
    for Dialect {
        name,
        variant,
        settings,
    } in dialects
    {
        writeln!(out, "    #[serde(rename = \"{name}\")]").unwrap();
        let fields: Vec<String> = settings
            .iter()
            .filter(|(key, _)| key != "usage")
            .map(|(key, setting)| format!("{}: {}", field_name(key), rust_type(key, setting)))
            .collect();
        if fields.is_empty() {
            writeln!(out, "    {variant},").unwrap();
        } else {
            writeln!(out, "    {variant} {{ {} }},", fields.join(", ")).unwrap();
        }
    }
    out.push_str("}\n");
}

fn write_settings(
    out: &mut String,
    Dialect {
        name,
        variant,
        settings,
    }: &Dialect,
) {
    // The defaults of the enums are the ones of their types.
    let is_derived = settings.iter().all(|(_, setting)| setting.r#enum.is_some());
    write!(
        out,
        "\n/// The settings of the `{name}` dialect.\n#[derive(Clone, Copy, Debug{}, PartialEq, Eq, Serialize)]\npub struct {variant}Settings {{\n",
        if is_derived { ", Default" } else { "" }
    )
    .unwrap();
    for (key, setting) in settings {
        writeln!(
            out,
            "    pub {}: {},",
            field_name(key),
            rust_type(key, setting)
        )
        .unwrap();
    }
    out.push_str("}\n");
    if !is_derived {
        write!(
            out,
            "\nimpl Default for {variant}Settings {{\n    fn default() -> Self {{\n        Self {{\n"
        )
        .unwrap();
        for (key, setting) in settings {
            writeln!(
                out,
                "            {}: {},",
                field_name(key),
                default_of(key, setting)
            )
            .unwrap();
        }
        out.push_str("        }\n    }\n}\n");
    }
}

fn write_enum(
    out: &mut String,
    Enum {
        name,
        users,
        values,
        default,
    }: &Enum,
) {
    let users: Vec<String> = users.iter().map(|user| format!("[`{user}`]")).collect();
    write!(
        out,
        "\n/// A value of {}.\n#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]\n#[non_exhaustive]\npub enum {name} {{\n",
        users.join(" and ")
    )
    .unwrap();
    for value in values {
        if value == default {
            out.push_str("    #[default]\n");
        }
        writeln!(
            out,
            "    #[serde(rename = \"{value}\")]\n    {},",
            pascal_case(value)
        )
        .unwrap();
    }
    out.push_str("}\n");
}

/// Returns the description for rustdoc, which links to the website and the fields.
fn description_of(schema: &Schema, property: &Property) -> String {
    let mut description = property
        .description
        .replace("](/docs/", &format!("]({WEBSITE}/docs/"));
    for name in schema.properties.keys() {
        let field = snake_case(name);
        // A name of one word may be another thing (e.g. the `timeout` error).
        if field != *name {
            description =
                description.replace(&format!("`{name}`"), &format!("[`{field}`](Self::{field})"));
        }
    }
    if property.unit.is_some() {
        description.push_str("\n\n`None` is infinite.");
    }
    description
}

fn write_doc(out: &mut String, doc: &str, indent: &str) {
    for line in doc.lines() {
        writeln!(out, "{}", format!("{indent}/// {line}").trim_end()).unwrap();
    }
}

fn rust_type(name: &str, property: &Property) -> String {
    if name == "dialect" {
        return "DialectSettings".to_owned();
    }
    if property.r#enum.is_some() {
        return type_name(&property.scala_type);
    }
    match property.scala_type.as_str() {
        "Boolean" => "bool",
        "Int" => "i32",
        "Long" => "i64",
        "Double" => "f64",
        "Duration" => "Option<Duration>",
        "Map[String, String]" => "BTreeMap<String, String>",
        scala_type => panic!("{name} has an unknown type: {scala_type}"),
    }
    .to_owned()
}

fn default_of(name: &str, property: &Property) -> String {
    let default = property.default.as_ref().unwrap();
    if name == "dialect" {
        return "DialectSettings::default()".to_owned();
    }
    if property.r#enum.is_some() {
        return format!("{}::default()", type_name(&property.scala_type));
    }
    match property.scala_type.as_str() {
        "Boolean" => default.as_bool().unwrap().to_string(),
        "Int" | "Long" => default.as_i64().unwrap().to_string(),
        "Double" => format!("{:?}", default.as_f64().unwrap()),
        "Duration" => match default.as_u64() {
            Some(millis) => format!("Some(Duration::from_millis({millis}))"),
            None => "None".to_owned(),
        },
        "Map[String, String]" => "BTreeMap::new()".to_owned(),
        scala_type => panic!("{name} has an unknown type: {scala_type}"),
    }
}

fn string(value: &Value) -> String {
    value.as_str().unwrap().to_owned()
}

fn field_name(key: &str) -> String {
    if key == "type" {
        "r#type".to_owned()
    } else {
        snake_case(key)
    }
}

/// Returns the name of the Rust type of a Scala type (e.g. `PcreUsage` of `Dialect.PCRE.Usage`).
fn type_name(scala_type: &str) -> String {
    scala_type
        .split('.')
        .filter(|part| *part != "Dialect")
        .map(|part| {
            if part.chars().all(|c| c.is_ascii_uppercase()) {
                capitalize(&part.to_lowercase())
            } else {
                part.to_owned()
            }
        })
        .collect()
}

/// Returns the name of the variant of a value (e.g. `CharClass` of `char-class`).
fn pascal_case(value: &str) -> String {
    value.to_lowercase().split('-').map(capitalize).collect()
}

/// Returns the name in snake case, where an acronym is a word (e.g. `max_dfa_size` of `maxDFASize`).
fn snake_case(name: &str) -> String {
    let chars: Vec<char> = name.chars().collect();
    let mut result = String::new();
    for (i, c) in chars.iter().enumerate() {
        let is_start = c.is_uppercase()
            && i > 0
            && (chars[i - 1].is_lowercase() || chars.get(i + 1).is_some_and(|c| c.is_lowercase()));
        if is_start {
            result.push('_');
        }
        result.extend(c.to_lowercase());
    }
    result
}

fn camel_case(name: &str) -> String {
    let (head, tail) = name.split_once('_').unwrap_or((name, ""));
    head.to_owned() + &tail.split('_').map(capitalize).collect::<String>()
}

fn capitalize(word: &str) -> String {
    let mut chars = word.chars();
    chars
        .next()
        .map_or(String::new(), |c| c.to_uppercase().chain(chars).collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parameters_are_up_to_date() {
        assert!(
            fs::read_to_string(output_path()).unwrap() == generate(),
            "run `cargo run -p parameters-gen`"
        );
    }
}
