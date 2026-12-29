//! The encoding of the values that JSON has in another form.

use std::time::Duration;

use serde::{Deserialize, Deserializer, Serializer};

use crate::Match;

pub(crate) fn serialize_duration<S: Serializer>(
    duration: &Option<Duration>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    match duration {
        Some(duration) => serializer.serialize_u128(duration.as_millis()),
        None => serializer.serialize_none(),
    }
}

pub(crate) fn deserialize_duration<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Duration, D::Error> {
    u64::deserialize(deserializer).map(Duration::from_millis)
}

pub(crate) fn deserialize_optional_duration<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<Duration>, D::Error> {
    Option::<u64>::deserialize(deserializer).map(|millis| millis.map(Duration::from_millis))
}

/// Reads a string, or an array of UTF-16 code units, whose lone surrogates are replaced.
pub(crate) fn deserialize_string<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<String, D::Error> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Text {
        String(String),
        Units(Vec<u16>),
    }

    Text::deserialize(deserializer).map(|text| match text {
        Text::String(string) => string,
        Text::Units(units) => String::from_utf16_lossy(&units),
    })
}

/// Reads a match, or `null`, where a capture is the pair of the begin and the end, or `null` for an unset one.
pub(crate) fn deserialize_match<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<Match>, D::Error> {
    let captures = Option::<Vec<Option<(usize, usize)>>>::deserialize(deserializer)?;
    let range = |(begin, end)| begin..end;
    Ok(captures.map(|captures| captures.into_iter().map(|c| c.map(range)).collect()))
}
