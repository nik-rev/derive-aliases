//! Test that multiple `derive_aliases::derive` attributes
//! in a row won't mess up helper attribute name resolution
//! on the field
//!
//! https://github.com/nik-rev/derive-aliases/issues/4
#![feature(macro_metavar_expr, macro_metavar_expr_concat)]
#![allow(nonstandard_style)]

mod derive_alias {
    derive_aliases::define! {
        Serialize = ::serde::Serialize;
        Clone = ::core::clone::Clone;
    }
}

#[derive_aliases::derive(..Serialize, Debug)]
#[derive_aliases::derive(..Clone)]
struct regular {
    #[serde(skip_serializing_if = "Option::is_none")]
    field: Option<()>,
}

derive_aliases::test! { regular
    #[cfg_attr(all(), ::core::prelude::v1::derive(Debug))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::core::clone::Clone))]
}

runtime_test!(regular);

/////////////////////////////////////////////////////////

#[derive_aliases::derive(..Clone, Debug)]
#[derive_aliases::derive(..Serialize)]
struct swapped {
    #[serde(skip_serializing_if = "Option::is_none")]
    field: Option<()>,
}

derive_aliases::test! { swapped
    #[cfg_attr(all(), ::core::prelude::v1::derive(Debug))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::core::clone::Clone))]
    #[cfg_attr(all(), ::core::prelude::v1::derive(::serde::Serialize))]
}

runtime_test!(swapped);

/////////////////////////////////////////////////////////

// This is a known issue.
//
// It cannot work because the standard library `derive` attribute
// expands first, and the `serde` helper is not removed, which
// leads to a name resolution error. There's nothing we can do about that.
//
// #[derive(serde::Serialize)]
// #[derive_aliases::derive(..Clone)]
// struct A2 {
//     #[serde(skip_serializing_if = "Option::is_none")]
//     field: Option<()>,
// }

/////////////////////////////////////////////////////////

macro_rules! runtime_test {
    ($ident:ident) => {
        #[test]
        fn ${concat(test_serialize_, $ident)}() {
            let value = $ident { field: None };
            let value = serde_json::to_string(&value).unwrap();
            assert_eq!(value, "{}");
        }
    };
}
use runtime_test;
