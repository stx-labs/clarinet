use std::str::FromStr;

use clarity_types::representations::CONTRACT_MAX_NAME_LENGTH;
use clarity_types::ContractName;

/// A name a contract can be published under: 1 to 40 bytes, starting with a
/// letter, followed by letters, digits, `-` or `_`. Like `ContractName`, it
/// also accepts `__transient`, which deploys refuse from epoch 4.1.
///
/// `ContractName` alone is not enough. It accepts up to 128 bytes, the limit
/// for contract principals carried in Clarity values before epoch 4.1, but a
/// transaction publishing or calling such a name can't be serialized.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeployableContractName(ContractName);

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
        for name in [
            "a",
            "counter",
            "my-contract_2",
            &"a".repeat(40),
            "__transient",
        ] {
            let parsed: ContractName = name.parse::<DeployableContractName>().unwrap().into();
            assert_eq!(parsed.as_str(), name);
        }
    }

    #[test]
    fn rejects_names_the_codec_cannot_serialize() {
        let too_long = "a".repeat(41);
        // Still a valid `ContractName`, which is why the stricter type exists.
        assert!(ContractName::try_from(too_long.as_str()).is_ok());
        assert_eq!(
            too_long.parse::<DeployableContractName>(),
            Err(InvalidContractName::TooLong {
                name: too_long.clone()
            })
        );
        assert_eq!(
            InvalidContractName::TooLong { name: too_long }.to_string(),
            format!(
                "contract name '{}' is 41 bytes long, the limit is 40",
                "a".repeat(41)
            )
        );
        // Longer than `ContractName` allows: report the length, not the characters.
        assert!(matches!(
            "a".repeat(129).parse::<DeployableContractName>(),
            Err(InvalidContractName::TooLong { .. })
        ));
    }

    #[test]
    fn rejects_malformed_names() {
        for name in ["", "1abc", "-abc", "a$b", "a.b", "a b", "é"] {
            assert_eq!(
                name.parse::<DeployableContractName>(),
                Err(InvalidContractName::Malformed { name: name.into() }),
                "{name}"
            );
        }
    }
}
