//! Test that multiple `derive_aliases::derive` attributes
//! in a row won't mess up helper attribute name resolution
//! on the container
#![feature(macro_metavar_expr, macro_metavar_expr_concat)]
#![allow(nonstandard_style)]

mod derive_alias {
    derive_aliases::define! {
        Serialize = ::serde::Serialize;
        Deserialize = ::serde::Deserialize;
        Clone = ::core::clone::Clone;
    }
}

/////////////////////////////////////////////////////////

#[derive_aliases::derive(..Serialize, ..Deserialize, Debug)]
#[derive_aliases::derive(..Clone)]
#[serde(deny_unknown_fields)]
struct multiple_derive_row {}

derive_aliases::test! { multiple_derive_row
    #[cfg_attr(all(), ::core::prelude::v1::derive(Debug))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Deserialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::core::clone::Clone))]
    #[serde(deny_unknown_fields)]
}

runtime_test!(multiple_derive_row);

/////////////////////////////////////////////////////////

#[derive_aliases::derive(..Clone, Debug)]
#[derive_aliases::derive(..Serialize, ..Deserialize)]
#[serde(deny_unknown_fields)]
struct multiple_derive_swapped {}

derive_aliases::test! { multiple_derive_swapped
    #[cfg_attr(all(), ::core::prelude::v1::derive(Debug))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::core::clone::Clone))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Deserialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
    #[serde(deny_unknown_fields)]
}

runtime_test!(multiple_derive_swapped);

/////////////////////////////////////////////////////////

#[derive_aliases::derive(..Serialize, ..Deserialize, Debug)]
#[serde(deny_unknown_fields)]
#[derive_aliases::derive(..Clone)]
struct attribute_between_derives {}

derive_aliases::test! { attribute_between_derives
    #[cfg_attr(all(), ::core::prelude::v1::derive(Debug))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Deserialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
    #[serde(deny_unknown_fields)]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::core::clone::Clone))]
}

runtime_test!(attribute_between_derives);

/////////////////////////////////////////////////////////

#[derive_aliases::derive(::serde::Serialize, ::serde::Deserialize, Debug)]
#[serde(deny_unknown_fields)]
struct mixed_path_and_alias {}

derive_aliases::test! { mixed_path_and_alias
    #[::core::prelude::v1::derive(::serde::Serialize, ::serde::Deserialize, Debug,)]
    #[serde(deny_unknown_fields)]
}

runtime_test!(mixed_path_and_alias);

/////////////////////////////////////////////////////////

#[derive_aliases::derive(..Serialize, ..Deserialize)]
#[serde(deny_unknown_fields)]
#[derive(::core::clone::Clone, Debug)]
struct alias_above_std_derive {}

derive_aliases::test! { alias_above_std_derive
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Deserialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
    #[serde(deny_unknown_fields)]
    #[::core::prelude::v1::derive(::core::clone::Clone, Debug)]
}

runtime_test!(alias_above_std_derive);

/////////////////////////////////////////////////////////

macro_rules! runtime_test {
    ($ident:ident) => {
        #[test]
        fn ${concat(test_deny_unknown_, $ident)}() {
            let json = r#"{"extra_field": 42}"#;
            let result: Result<$ident, _> = serde_json::from_str(json);
            let error = result.expect_err("extra field is present but struct is marked #[serde(deny_unknown_fields)], error is expected");
            assert!(
                 error.to_string().contains("unknown field `extra_field`"),
                "Error message did not contain expected text: {error}",
            );
        }
    };
}
use runtime_test;
