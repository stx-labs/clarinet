use std::fmt;
use std::ops::Deref;
use std::str::FromStr;

use clarity_types::representations::CONTRACT_MAX_NAME_LENGTH;
use clarity_types::ContractName;
use serde::{Deserialize, Deserializer};

/// A name a contract can be published under: 1 to 40 bytes, starting with a
/// letter, followed by letters, digits, `-` or `_`. Like `ContractName`, it
/// also accepts `__transient`, which deploys refuse from epoch 4.1.
///
/// `ContractName` alone is not enough. It accepts up to 128 bytes, the limit
/// for contract principals carried in Clarity values before epoch 4.1, but a
/// transaction publishing or calling such a name can't be serialized.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeployableContractName(ContractName);

impl Deref for DeployableContractName {
    type Target = ContractName;

    fn deref(&self) -> &ContractName {
        &self.0
    }
}

impl fmt::Display for DeployableContractName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum InvalidContractName {
    #[error(
        "contract name '{name}' is {} bytes long, the limit is {}",
        .name.len(),
        CONTRACT_MAX_NAME_LENGTH
    )]
    TooLong { name: String },
    #[error(
        "contract name '{name}' must start with a letter, followed by letters, digits, '-' or '_'"
    )]
    Malformed { name: String },
}

impl FromStr for DeployableContractName {
    type Err = InvalidContractName;

    fn from_str(name: &str) -> Result<Self, Self::Err> {
        if name.len() > CONTRACT_MAX_NAME_LENGTH {
            return Err(InvalidContractName::TooLong { name: name.into() });
        }
        ContractName::try_from(name)
            .map(Self)
            .map_err(|_| InvalidContractName::Malformed { name: name.into() })
    }
}

/// Lets `?` report the error from the many functions returning `Result<_, String>`.
impl From<InvalidContractName> for String {
    fn from(error: InvalidContractName) -> Self {
        error.to_string()
    }
}

impl<'de> Deserialize<'de> for DeployableContractName {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        String::deserialize(deserializer)?
            .parse()
            .map_err(serde::de::Error::custom)
    }
}

/// For a name that is already valid and only needs its length checked.
impl TryFrom<&ContractName> for DeployableContractName {
    type Error = InvalidContractName;

    fn try_from(name: &ContractName) -> Result<Self, Self::Error> {
        if name.as_str().len() > CONTRACT_MAX_NAME_LENGTH {
            return Err(InvalidContractName::TooLong {
                name: name.to_string(),
            });
        }
        Ok(Self(name.clone()))
    }
}

impl From<DeployableContractName> for ContractName {
    fn from(name: DeployableContractName) -> Self {
        name.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn accepts_names_up_to_the_limit() {
        // `__transient` can be published before epoch 4.1.
        for name in ["counter", &"a".repeat(40), "__transient"] {
            let parsed: ContractName = name.parse::<DeployableContractName>().unwrap().into();
            assert_eq!(parsed.as_str(), name);
        }
    }

    #[test]
    fn rejects_names_that_cannot_be_published() {
        // 129 bytes is not a `ContractName` either: the length is still what's reported.
        for len in [41, 129] {
            let name = "a".repeat(len);
            assert_eq!(
                name.parse::<DeployableContractName>(),
                Err(InvalidContractName::TooLong { name })
            );
        }
        for name in ["", "1abc"] {
            assert_eq!(
                name.parse::<DeployableContractName>(),
                Err(InvalidContractName::Malformed { name: name.into() })
            );
        }
    }
}
