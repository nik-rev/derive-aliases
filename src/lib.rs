// //! [![crates.io](https://img.shields.io/crates/v/derive_aliases?style=flat-square&logo=rust)](https://crates.io/crates/derive_aliases)
// //! [![docs.rs](https://img.shields.io/badge/docs.rs-derive_aliases-blue?style=flat-square&logo=docs.rs)](https://docs.rs/derive_aliases)
// //! ![license](https://img.shields.io/badge/license-Apache--2.0_OR_MIT-blue?style=flat-square)
// //! ![msrv](https://img.shields.io/badge/msrv-1.75-blue?style=flat-square&logo=rust)
// //! [![github](https://img.shields.io/github/stars/nik-rev/derive-aliases)](https://github.com/nik-rev/derive-aliases)
// //!
// //! This crate improves Rust's `derive` macro by supporting user-defined Derive aliases.
// //!
// //! ```toml
// //! [dependencies]
// //! derive_aliases = "0.4"
// //! ```
// //!
// //! # Usage
// //!
// //! Define aliases using [`define!`](define), and use them with [`#[derive]`](derive):
// //!
// //! ```
// //! mod derive_alias {
// //!     // Define the aliases
// //!     derive_aliases::define! {
// //!         Eq = ::core::cmp::PartialEq, ::core::cmp::Eq;
// //!         Ord = ..Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord;
// //!         Copy = ::core::marker::Copy, ::core::clone::Clone;
// //!     }
// //! }
// //!
// //! use derive_aliases::derive;
// //!
// //! // Use the aliases:
// //! #[derive(Debug, ..Ord, ..Copy)]
// //! struct User;
// //! # fn main() {}
// //! ```
// //!
// //! The above expands to this:
// //!
// //! ```
// //! #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Copy, Clone)]
// //! struct User;
// //! ```
// //!
// //! - `#[derive(..Eq)]`
// //!    - expands to `#[derive(::core::cmp::PartialEq, ::core::cmp::Eq)]`
// //! - `#[derive(..Ord)]`
// //!    - expands to `#[derive(..Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord)]`
// //!    - ...which expands to `#[derive(::core::cmp::PartialEq, ::core::cmp::Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord)]`
// //!
// //! **How it works:**
// //!
// //! - `derive_aliases::define!` expands to a bunch of `macro_rules!` items. Each macro item is the real alias
// //! - `#[derive_aliases::derive]` expands to a bunch of calls to macros at `crate::derive_alias`
// //!
// //! # IDE Support
// //!
// //! Hovering over an alias `#[derive(..Alias)]` shows *exactly* what it expands into, and even Goto Definition directly brings you where the alias is defined.
// //!
// //! ![IDE Support](https://raw.githubusercontent.com/nik-rev/derive-aliases/main/assets/ide_support.png)
// //!
// //! # Tip
// //!
// //! To globally override `#[std::derive]` with [`#[derive_aliases::derive]`](derive), add the following:
// //!
// //! ```
// //! #[macro_use(derive)]
// //! extern crate derive_aliases;
// //! ```
// //!
// //! The above lets you [`define!`](define) aliases and then use them anywhere in your crate!
// //!
// //! I have put a **ton** of effort into optimizing `derive_aliases` to be as zero-cost as possible in terms of compile-time over the standard library's `derive`,
// //! so don't worry about any overhead of `#[derive_aliases::derive]` even when no aliases are used! `derive_aliases` has 0 dependencies (not even `quote` or `syn`!)
// //!
// //! # Derives are de-duplicated
// //!
// //! Each derive alias expands into a bunch of derives, then de-duplicated. If there are 2 or more of the same derive, only 1 is kept.
// //! This is useful when there are some "pre-requisite" derives needed, but if they already exist then don't add them (instead of compile error'ing).
// //!
// //! ```rust
// //! extern crate zerocopy;
// //! # #[macro_use]
// //! # extern crate derive_aliases;
// //!
// //! mod derive_alias {
// //!     derive_aliases::define! {
// //!         FastHash = ::zerocopy::ByteHash, ::zerocopy::Immutable, ::zerocopy::IntoBytes;
// //!         FastEq = ::zerocopy::ByteEq, ::zerocopy::Immutable, ::zerocopy::IntoBytes;
// //!     }
// //! }
// //!
// //! # mod _1 {
// //! #[derive(..FastHash)]
// //! struct Example;
// //! # }
// //!
// //! // expands to:
// //! # mod _1a {
// //! #[derive(::zerocopy::ByteHash, ::zerocopy::Immutable, ::zerocopy::IntoBytes)]
// //! struct Example;
// //! # }
// //!
// //!
// //!
// //! # mod _2 {
// //! #[derive(..FastEq)]
// //! struct Example;
// //! # }
// //!
// //! // expands to:
// //! # mod _2a {
// //! #[derive(::zerocopy::ByteEq, ::zerocopy::Immutable, ::zerocopy::IntoBytes)]
// //! struct Example;
// //! # }
// //!
// //!
// //!
// //! # mod _3 {
// //! #[derive(..FastEq, ..FastHash)]
// //! struct Example;
// //! # }
// //!
// //! // expands to:
// //! # mod _3a {
// //! #[derive(::zerocopy::ByteEq, ::zerocopy::ByteHash, ::zerocopy::Immutable, ::zerocopy::IntoBytes)]
// //! struct Example;
// //!
// //! // note that the 2 `Immutable` and 2 `IntoBytes` derives were de-duplicated
// //! # }
// //! # fn main() {}
// //! ```
// //!
// //! # Splitting up derive aliases
// //!
// //! All derive aliases must exist at your `crate::derive_alias`, so invoke the `derive_aliases::define!` macro there.
// //!
// //! You can break [`define!`](define) apart into multiple definitions:
// //!
// //! ```
// //! # use derive_aliases::derive;
// //! #
// //! mod derive_alias {
// //!     mod foo {
// //!         derive_aliases::define! {
// //!             Eq = ::core::cmp::Eq, ::core::cmp::PartialEq;
// //!             Ord = ::core::cmp::PartialOrd, ::core::cmp::Ord, ..Eq;
// //!         }
// //!     }
// //!     mod bar {
// //!         derive_aliases::define! {
// //!             Copy = ::core::marker::Copy, ::core::clone::Clone;
// //!             StdTraits = ..Eq, ..Ord, ..Copy, ::core::fmt::Debug, ::core::hash::Hash;
// //!         }
// //!     }
// //!
// //!     pub(crate) use foo::{Eq, Ord};
// //!     pub(crate) use bar::{Copy, StdTraits};
// //! }
// //!
// //! #[derive(..StdTraits)]
// //! struct User;
// //! # fn main() {}
// //! ```
// //!
// //! The above Just Works. Most importantly, derive aliases need to available at `crate::derive_alias`.
// //!
// //! # Sharing derives across multiple crates
// //!
// //! Use `#![export_derive_aliases]` inside of a call to [`derive_aliases::define!`](define) to allow aliases to be used in other crates:
// //!
// //! ```
// //! // crate `foo`:
// //! pub mod derive_alias {
// //!     derive_aliases::define! {
// //!         #![export_derive_aliases]
// //!
// //!         Eq = ::core::cmp::PartialEq, ::core::cmp::Eq;
// //!         Copy = ::core::marker::Copy, ::core::clone::Clone;
// //!     }
// //! }
// //! # fn main() {}
// //! ```
// //!
// //! In another crate, import the aliases:
// //!
// //! ```
// //! # macro_rules! x { () => {
// //! // crate which contains `Eq` and `Ord` aliases
// //! extern crate foo;
// //!
// //! pub mod derive_alias {
// //!     // import aliases from that crate
// //!     use foo::derive_alias::*;
// //!
// //!     derive_aliases::define! {
// //!         Ord = ..Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord;
// //!     }
// //! }
// //! use derive_aliases::derive;
// //!
// //! #[derive(..Ord, ..Copy, Debug)]
// //! struct User;
// //! # }; }
// //! # fn main() {}
// //! ```
// //!
// //! For details, hover over `#![export_derive_aliases]` in your editor
#![cfg_attr(feature = "__integration_test", feature(macro_metavar_expr))]
#![no_std]
#![allow(clippy::crate_in_macro_def)]

#[doc(inline)]
pub use derive_aliases_proc_macro::define;

#[doc(inline)]
pub use derive_aliases_proc_macro::derive;

#[doc(hidden)]
pub use derive_aliases_proc_macro::fold_attr;

/// This is the main macro that makes `derive_aliases` possible
///
/// At a high level:
///
/// - Invocation of `new_alias!` creates a new alias, which is a `macro_rules!`.
///   So an invocation of `derive_aliases::define!` expands to a bunch of invocations of `new_alias!` each of
///   which expand to `macro_rules!` alias
///
/// - The `#[derive_aliases::derive]` macro takes the item it is applied to `:item` and nests it inside of a
///   bunch of `macro_rules!` aliases located at `crate::derive_alias`
///
/// All of this must happen while keeping compile-times **extremely fast**.
///
/// # Special tokens
///
/// When input to the generated macro starts with:
///
/// - '%': This macro is being called as an extern alias.
///
///   What this means is that an alias from another invocation of `derive_aliases::define!` referred
///   to this alias, so what we do is INJECT this alias's derives into the "extern alias"'s derive list.
///
/// - '@': There are derive aliases to expand
///
/// # Example
///
/// Here's the simplest possible example. It defines an alias `..Eq` which expands to `Eq, PartialEq`. This macro will be invoked from `crate::derive_alias` module.
///
/// ```ignore
///  derive_aliases::define! {
///      Eq = ::core::cmp::Eq, ::core::cmp::PartialEq;
///  }
/// ```
///
/// The first expansion is this:
///
/// ```ignore
/// ::derive_aliases::__internal_derive_aliases_new_alias! {
///     "..." a $ Eq! [::core::cmp::PartialEq], [::core::cmp::Eq],
/// }
/// pub(crate) use Eq;
/// ```
///
/// - `"..."` contains the documentation, stuff passed to `#[doc = "..."]` so user gets a nice overview of what happens on hover,
///   but it is pretty long and so we omit it
///
/// - `a` is the "visibility mode" of the alias. `a` and `b` are the two possible modes. in `a` (the default) the macro is not
///   exported from the crate root, but in `b` it is. and this must be explicitly requested with the `#![export_derive_aliases]` attribute
///
///   In any case the derive `Alias` will be available at `crate::derive_alias::Alias`, but with `b` it is also available at the crate root (due to
///   a limitation of the declarative macros)
///
/// - Because `new_alias!` itself creates a `macro_rules!` we need the `$` token inside of the `macro_rules!` definition. But we can't use `$`
///   since that refers to the meta-variables captured by `new_alias!` and now the macro created *inside* `new_alias!`. So we do the 2nd
///   best thing and have `$_:tt` which is always `$`. This allows us to use `$_` instead of `$` inside of the macro definition
///
/// - Next is `Eq!`, which is the real name of the macro that we'll `pub use ... as Eq`. The `macro_rules!` alias defined by `new_alias!` will
///   refer to *itself* at exactly that position, as it will do some recursive TT munching by calling itself
///
/// - Next we have a bunch of paths inside of `[]`: `[$($path:tt)*]`. These paths are the *fully resolved* paths that the alias itself expands to.
///   They do *not* reference another alias. So given this:
///
///   ```ignore
///    derive_aliases::define! {
///        Eq = ::core::cmp::Eq, ::core::cmp::PartialEq;
///        Ord = ::core::cmp::Ord, ::core::cmp::PartialOrd, ..Eq;
///    }
///   ```
///
///   The `Ord` alias will expand to an invocation of `new_alias!` like this:
///
///   ```ignore
///   ::derive_aliases::__internal_derive_aliases_new_alias! {
///       "..." a $ Ord! [::core::cmp::PartialEq], [::core::cmp::Eq], [::core::cmp::Ord], [::core::cmp::PartialOrd],
///   }
///   pub(crate) use Ord;
///   ```
///
///   Because the `define!` macro itself references alias `..Eq` which it itself defines, we are able to "inline" all the aliases
///   to make it more performant. However, we also allow to refer to aliases that were **not** defined inside of the same `define!` call.
///   I'll explain how this is possible later.
///
///   **Back to `[$($path:tt)*]`**. We essentially use that instead of `$path:path` because you cannot compare 2 `:path` meta-variables. it's
///   as simple as that. We **must** compare them, but we can't. But we CAN compare 1 `[$($path:tt)*]` with another `[$($path:tt)*]`
///
///   **Why we need to compare**: Our aliases have the important property that they act as *sets*. 2 aliases that expand to a bunch of derives,
///   both expansions contain e.g. `::core::clone::Clone` derive. **But they can be used together**. They are merged like `HashSet`s.
///
///   **How the merger happens**: It's a recursion. Essentially, if our CURRENT alias adds `A` and `B` but we have `A, B, C, D`. We recurse to remove
///   `A` and `B` from the set to get `C, D`. Then we add `A, B` again to get `A, B, C, D`. If any of `A` or `B` already existed, they won't be added
///   again. If they didn't, they will be added now
///
/// Let's look at what `new_alias!` expands to now:
///
/// ```ignore
/// ::derive_aliases::__internal_derive_aliases_new_alias! {
///     "..." a $ Eq! [::core::cmp::PartialEq], [::core::cmp::Eq],
/// }
/// pub(crate) use Eq;
/// ```
///
/// The above expands into this:
///
/// ```ignore
/// macro_rules! Eq { /* ... */ }
/// pub(crate) use Eq;
/// ```
///
/// The insides of this `macro_rules!` alias are not shown, as it's pretty big. And it won't make much sense to try and
/// comprehend the generated `macro_rules!` alias. So instead let's see what an invocation of `#[derive]` expands to:
///
/// ```ignore
/// #[derive(Debug, ..Eq)]
/// struct Example;
/// ```
///
/// Expansion is this:
///
/// ```ignore
/// crate::derive_alias::Eq! { @[Debug,] [struct Example;] [] }
/// ```
///
/// 1. We collect all normal non-alias derives inside of `[...]`, so `Debug, Clone` will be collected as `Debug, Clone,`
/// 1. The actual `:item` that we apply this to is wrapped inside of `[]` entirely. This is incredibly efficient - we do **not**
///    parse the `:item` itself, so it is just `:tt`. We pass this `:tt` everywhere. It is a SINGLE `TokenTree`, so it is very, very
///    efficient to just pass it around. We only match on it as `[$($tt:tt)*]` to actually apply the alias at the END.
///
///    This is one of the KEY things that keeps compile-time for this macro extremely fast. We **do not** want to add any overhead **at all**.
/// 1. Finally we have the empty `[]`. this is the **accumulator**. As we resolve more and more derives, we'll add all of them to this `[]`
///    After we've resolved all the derives, we take all the things inside this `[]` and pass it to `#[std::deive]`.
/// 1. `crate::derive_alias::Eq!` is referencing the actual `macro_rules!` alias that we explained earlier. This macro knows that
///    it expands to derives `::core::cmp::PartialEq` and `::core::cmp::Eq` so it will add them to the `[]` accumulator mentioned previously
/// 1. The `@` is just a glyph to keep compile times very fast. The insides of `macro_rules!` alias `Eq` contain a lot of rules, but
///    since we start with `@` Rust's algorithm can discard all of the rules that do not match the first token, making compile-times very fast
///
/// Let's examine every stage of the expansion of the above:
///
/// ```ignore
/// crate::derive_alias::Eq! { @[Debug,] [struct Example;] [] }
///
/// crate::derive_alias::Eq! { ?[Debug,][struct Example;][][] }
///
/// #[::core::prelude::v1::derive(Debug, ::core::cmp::PartialEq, ::core::cmp::Eq)]
/// struct Example;
/// ```
///
/// # Example with derives that conflict
///
/// As you can see this expansion is **very** simple because it just directly expands to the `std::derive`.
/// However, it gets a lot more interesting when there are multiple aliases involved, and these aliases may contain
/// derives that are overlapping and should be merged.
///
/// Given these aliases:
///
/// ```ignore
/// derive_aliases::define! {
///     Eq = ::core::cmp::Eq, ::core::cmp::PartialEq;
///     Ord = ::core::cmp::Ord, ::core::cmp::PartialOrd, ..Eq;
/// }
/// ```
///
/// They'll expand to this:
///
/// ```ignore
/// ::derive_aliases::__internal_derive_aliases_new_alias! {
///     "..." a $ Ord! [::core::cmp::PartialEq], [::core::cmp::Eq], [::core::cmp::Ord], [::core::cmp::PartialOrd],
/// }
/// pub(crate) use Ord;
///
/// ::derive_aliases::__internal_derive_aliases_new_alias! {
///     "..." a $ Eq! [::core::cmp::PartialEq], [::core::cmp::Eq],
/// }
/// pub(crate) use Eq;
/// ```
///
/// Then expanding these aliases:
///
/// ```ignore
/// #[derive(Debug, ..Eq, ..Ord)]
/// struct Example;
/// ```
///
/// Will expand to this:
///
/// ```ignore
/// crate::derive_alias::Ord! { crate::derive_alias::Eq,(@[Debug,] [struct Example;]) [] }
/// ```
///
/// Now it's a little more interesting. We are nesting the aliases 1 inside the other. Let's examine
/// every state of their expansions (with `trace_macros!(true)`):
///
/// ```ignore
/// crate::derive_alias::Ord! { crate::derive_alias::Eq,(@[Debug,] [struct Example;]) [] }
/// crate::derive_alias::Ord! { #crate::derive_alias::Eq,(@[Debug,] [struct Example;]) [] [] }
///
/// // first, the Ord! simply inserts all of its expansions into our stack
/// crate::derive_alias::Eq! { @[Debug,] [struct Example;] [[::core::cmp::PartialEq],[::core::cmp::Eq],[::core::cmp::Ord],[::core::cmp::PartialOrd],] }
///
/// // alias `Eq` expands to `::core::cmp::Eq` and `::core::cmp::PartialEq`. Because these can't just be added (they conflict with each-other)
/// // we go through all existing derives in our stack and remove all of those that are exactly `::core::cmp::PartialEq` and `::core::cmp::Eq`
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [[::core::cmp::PartialEq],[::core::cmp::Eq],[::core::cmp::Ord],[::core::cmp::PartialOrd],] [] }
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [[::core::cmp::PartialEq],[::core::cmp::Eq],[::core::cmp::Ord],[::core::cmp::PartialOrd],] [] }
///
/// // Removed `PartialEq`
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [[::core::cmp::Eq],[::core::cmp::Ord],[::core::cmp::PartialOrd],] [] }
///
/// // Removed `Eq`
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [[::core::cmp::Ord],[::core::cmp::PartialOrd],] [] }
///
/// // Did NOT remove `Ord`, added it to the "good" pile (no conflicts)
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [[::core::cmp::PartialOrd],] [[::core::cmp::Ord],] }
///
/// // Did NOT remove `PartialOrd`, added it to the "good" pile (no conflicts)
/// crate::derive_alias::Eq! { ?[Debug,] [struct Example;] [] [[::core::cmp::Ord],[::core::cmp::PartialOrd],] }
///
/// // Now that our pile is totally empty, and we reached end of the expansion (signified by the `?` glyph)
/// // let's generate the real `#[std::derive]`
/// #[::core::prelude::v1::derive(Debug,::core::cmp::Ord,::core::cmp::PartialOrd,::core::cmp::PartialEq,::core::cmp::Eq,)] struct Example;
/// ```
///
/// What we learned:
///
/// 1. Each additional alias adds an extra level of nesting
/// 1. We resolve aliases 1-at-a-time. Each alias knows what derives it expands to.
/// 1. Each alias REMOVES all the same aliases that exist from the list of aliases to expand to.
/// 1. Once done, it adds it aliases to the end of the list
/// 1. The process is repeated for each alias
///
/// # Labels
///
/// ## <item>
///
/// The item that we will apply all of our #[derive] attributes to. For example:
///
/// [struct Foo;]
///
/// ## <regular-derives>
///
/// list of derives that did not come from alias expansion.
/// each derive is always followed by a comma. example:
///
/// [Debug,]
///
/// ## <derive-path>
///
/// A single derive path is represented as `[::core::clone::Clone]`
/// and we match on it with `$($tt:tt)*`, instead of using the `:path`
/// specifier - 2 `:path` specifiers are opaque and cannot be compared for equality,
/// but we CAN compare `$(tt:tt)*` for equality
///
/// This is never a derive alias.
///
/// ## <derive-paths>
///
/// This is a de-duplicated list of derive paths: `[::core::clone::Clone] [::core::marker::Copy]`
///
/// This list is the derives that we will expand to. The aliases are fully de-duplicated, so
/// no 2 identical paths exist.
///
/// ## <dup-derive-path>
///
/// This derive path is part of a list of derive paths (<dup-derive-paths>) and
/// this list MAY have duplicate derives
///
/// ## <definitely-dup-derive-path>
///
/// This derive is 100% duplicated, and will be removed
///
/// ## <dup-derive-paths>
///
/// This is like <derive-paths> but it MAY contain duplicate derives.
/// We will de-duplicate them, and turn this list into <derive-paths>
///
/// ## <next-alias>
///
/// Of the form: `$_ Alias:path`
///
/// After we are done processing the current alias, the next alias will be invoked, and
/// we will inject our <derive-paths> into it
///
/// ## <dedup-recursion>
///
/// This is a recursion. We are calling the current alias, again.
/// We will continue to do this until we have no more duplicates.
///
/// ## <next-alias-args>
///
/// Arguments to the macro <next-alias>: `($_($_ pass:tt)*)`
///
/// ## <finish>
///
/// We finally finish de-duplication and collection of all derives.
/// At this point, it's time to output the final item and all the associated #[derive]
/// attributes
#[doc(hidden)]
#[macro_export]
macro_rules! __internal_derive_aliases_new_alias {
    // visibility mode `a`
    (a $name:ident $($alias:tt)*) => {
        $($alias)*
        pub(crate) use $name;
    };
    // visibility mode `b`
    (b $name:ident $($alias:tt)*) => {
        #[doc(hidden)]
        #[macro_export]
        $($alias)*

        // use crate::derive_alias;
        #[doc(inline)]
        pub use $name;
    };
    (
        // documentation to show on hover for the alias: "..."
        $docs:literal

        // visibility mode `a` or `b`
        $vis_mode:ident

        // This is simply a `$` to create the inner Alias `macro_rules!`,
        // because the "escaped" `$$` syntax is currently unstable.
        $_:tt

        // Name of the Alias we are creating
        $NAME:ident!

        // <derive-paths>
        $(
            [
                { $($derives_cfg:tt)* }
                $($derives:tt)*
            ],
        )*
    ) => {
        $crate::__internal_derive_aliases_new_alias! {
            $vis_mode

            $NAME

            #[doc = $docs]
            #[allow(clippy::crate_in_macro_def)]
            macro_rules! $NAME {
                ///////////////////////////////////////////////////////////////

                // Ord! { # [{ cfg } Eq] ([{ cfg } Copy] (@ [{ cfg } Debug] [struct Foo;])), [] [] }
                //
                // PROCESSING COMPLETED. DELEGATE TO INNER ALIAS.
                //
                // We have removed all existing derives that COULD
                // conflict with derives coming from the expansion of the
                // CURRENT alias.
                //
                // Now let's forward to the inner alias to process further
                (#
                    // <next-alias>
                    [$_ ( $_ Alias_path:tt )*]

                    // <next-alias-args>
                    ($_($_ pass:tt)*)

                    // EMPTY = we have processed all derives
                    //
                    // <dup-derive-paths>
                    []

                    // <derive-paths>
                    [$_(
                        // <derive-path>
                        [ $_ ($_ deduplicated:tt)* ],
                    )*]
                ) => {
                    // Expand the inner alias
                    //
                    // <next-alias>
                    $_ ( $_ Alias_path )* ! {
                        // Call insides of the macro
                        //
                        // <next-alias-args>
                        $_($_ pass)*

                        // Add derives at the end of the list which was de-duplicated
                        //
                        // <derive-paths>
                        [
                            // Derives that were already existing, but filtered to EXCLUDE
                            // any derives for THIS alias
                            $_(
                                // <derive-path>
                                [$_($_ deduplicated)*],
                            )*

                            // All the derives for THIS alias: `$_ Alias`
                            $(
                                // <derive-path>
                                [
                                    { $($derives_cfg)* }
                                    $($derives)*
                                ],
                            )*
                        ]
                    }
                };

                // Remove each derive from the set
                //
                // This uses <dedup-recursion> to iterate through <dup-derive-paths> one-by-one,
                // removing any duplicate derives that exist.
                $(
                    // Remove a single CURRENT derive from the set
                    (#
                        // <next-alias>
                        $_ next_alias:tt

                        // <next-alias-args>
                        $_ pass:tt

                        // <dup-derive-paths>
                        [
                            // This STARTS WITH the derive currently being processed
                            [
                                // yes, we do NOT take into account the `cfg` at *all*
                                // for the purposes of de-duplication
                                $_ derives_cfg:tt
                                // <definitely-dup-derive-path>
                                $($derives)*
                            ],
                            $_ (
                                // <dup-derive-path>
                                [ $_ ($_ rest:tt)* ],
                            )*
                        ]

                        // <derive-paths>
                        [
                            $_ (
                                // <derive-path>
                                [ $_ ($_ deduplicated:tt)* ],
                            )*
                        ]
                    ) => {
                        // <dedup-recursion>
                        crate::derive_alias::$NAME! {
                            #

                            // <next-alias>
                            $_ next_alias

                            // <next-alias-args>
                            $_ pass

                            // <dup-derive-paths>
                            [$_ (
                                // <dup-derive-path>
                                [$_($_ rest)*],
                            )*]

                            // <derive-paths>
                            [$_ (
                                // <derive-path>
                                [ $_ ($_ deduplicated)* ],
                            )*]
                        }
                    };
                )*

                // Everything else is just added as-is
                (#
                    // <next-alias>
                    $_ next_alias:tt
                    // <next-alias-args>
                    $_ pass:tt

                    // <dup-derive-paths>
                    [
                        // the first path, which is 100% not a duplicate -
                        // because any duplicates would be removed in the
                        // earlier arms
                        //
                        // <derive-path>
                        [ $_first_cfg:tt $_($_ first:tt)* ],

                        $_(
                            // <dup-derive-path>
                            [ $_ ($_ rest:tt)* ],
                        )*
                    ]

                    // <derive-paths>
                    [
                        $_ (
                            // <derive-path>
                            [ $_ ($_ deduplicated:tt)* ],
                        )*
                    ]
                ) => {
                    crate::derive_alias::$NAME! {
                        // <next-alias>
                        #

                        $_ next_alias

                        // args for next alias
                        $_ pass

                        // process rest of the list
                        //
                        // <dup-derive-paths>
                        [
                            $_ (
                                // <dup-derive-path>
                                [$_($_ rest)*]
                            ,)*
                        ]

                        // <derive-paths>
                        [
                            // existing de-duplicated paths
                            $_(
                                // <derive-path>
                                [$_($_ deduplicated)*],
                            )*

                            // add last path to the end, we know it can't be duplicated.
                            // this one is 100% not a duplicate of any other ones
                            //
                            // <derive-path>
                            [
                                $_ first_cfg
                                $_($_ first)*
                            ],
                        ]
                    }
                };

                ///////////////////////////////////////////////////////////////
                // DONE
                //
                // <finish>
                //
                ///////////////////////////////////////////////////////////////

                // Now that we've removed the traits we want to add, Add them.
                // This guarantees there is NO duplicate of them here
                //
                // Copy! { ? [Debug,][struct Foo;] [] [[Ord], [PartialOrd], [PartialEq],] }
                (?
                    (
                        $_($_ attrs_before:tt)*
                    )

                    // <regular-derives>
                    [$_(
                        // <regular-derive>
                        [
                            { $_($_ regular_derives_cfg:tt)* }
                            $_($_ regular_derives:tt)*
                        ]
                    )*]

                    // For the first time, match against the item we will actually
                    // apply all of these derives to
                    //
                    // <item>
                    [
                        $_($_ item:tt)*
                    ]

                    // - No more maybe-duplicate derive paths for this alias
                    // - There is no nested alias
                    //
                    // <dup-derive-paths>
                    []

                    // <derive-paths>
                    [$_ (
                        // <derive-path>
                        [
                            { $_($_ deduplicated_cfg:tt)* }
                            $_ deduplicated:path
                        ],
                    )*]
                ) => {
                    crate::derive_alias::$NAME! { =
                        (
                            $_($_ attrs_before)*

                            // All derives that did not come from an expansion
                            //
                            // <regular-derives>
                            $_(
                                #[cfg_attr(
                                    $_($_ regular_derives_cfg)*,
                                    ::core::prelude::v1::derive($_($_ regular_derives)*)
                                )]
                            )*

                            // Derives that were de-duplicated for THIS alias
                            //
                            // <derive-paths>
                            $_(
                                #[cfg_attr(
                                    $_($_ deduplicated_cfg)*,
                                    ::core::prelude::v1::derive($_ deduplicated)
                                )]
                            )*

                            // Derives that come as a result of expansion of THIS alias
                            $(
                                #[cfg_attr(
                                    $($derives_cfg)*,
                                    ::core::prelude::v1::derive($($derives)*)
                                )]
                            )*
                        )

                        [
                            $_ ($_ item) *
                        ]
                    }
                };

                ///////////////////////////////////////////////////////////////

                // Remove each derive from the set
                $(
                    (?
                        $_ attrs_before:tt

                        // <regular-derives>
                        $regular_derives:tt
                        // <item>
                        $item:tt

                        // <dup-derive-paths>
                        [
                            // <definitely-dup-derive-path>
                            [
                                // yes, for the purposes of de-duplication
                                // we don't care about `cfg` at all
                                $_ derives_cfg:tt
                                $($derives)*
                            ],
                            // rest of the paths
                            $_ (
                                // <dup-derive-path>
                                [ $_ ($_ rest:tt)* ],
                            )*
                        ]

                        // <derive-paths>
                        [$_(
                            // <derive-path>
                            [ $_ ($_ deduplicated:tt)* ],
                        )*]
                    ) => {
                        crate::derive_alias::$NAME! { ?
                            $_ attrs_before

                            // <regular-derives>
                            $_ regular_derives
                            // <item>
                            $_ item

                            // <dup-derive-paths>
                            [$_ (
                                [
                                    // <dup-derive-path>
                                    $_($_ rest)*
                                ],
                            )*]

                            // <derive-paths>
                            [$_ (
                                // <derive-path>
                                [$_($_ deduplicated)*],
                            )*]
                        }
                    };
                )*
                // Everything else is just added as-is
                (?
                    $_ attrs_before:tt

                    // <regular-derives>
                    $_ regular_derives:tt
                    // <item>
                    $_ item:tt

                    // <dup-derive-paths>
                    [
                        // <derive-path>
                        [
                            $_ first_cfg:tt
                            $_($_ first:tt)*
                        ],
                        $_(
                            // <derive-path>
                            [ $_ ($_ rest:tt)* ],
                        )*
                    ]

                    // <derive-paths>
                    [
                        $_ (
                            // <derive-path>
                            [ $_ ($_ deduplicated:tt)* ],
                        )*
                    ]
                ) => {
                    crate::derive_alias::$NAME! { ?
                        $_ attrs_before

                        // <regular-derives>
                        $_ regular_derives
                        // <item>
                        $_ item

                        // <dup-derive-paths>
                        [$_(
                            // <dup-derive-path>
                            [$_($_ rest)*],
                        )*]

                        // <derive-paths>
                        [
                            $_(
                                // <derive-path>
                                [$_($_ deduplicated)*],
                            )*

                            // <derive-path>
                            [
                                $_ first_cfg
                                $_($_ first)*
                            ],
                        ]
                    }
                };

                // Reached the base case. No more nested aliases
                (@
                    $_ attrs_before:tt

                    // <regular-derives>
                    $_ regular_derives:tt
                    // <item>
                    $_ item:tt
                    // <dup-derive-paths>
                    [$_ (
                        // <dup-derive-paths>
                        [ $_ ($_ derives:tt)* ],
                    )*]
                ) => {
                    // Add the existing derives but de-duplicate
                    crate::derive_alias::$NAME! { ?
                        $_ attrs_before

                        // <regular-derives>
                        $_ regular_derives
                        // <item>
                        $_ item

                        // <dup-derive-paths>
                        [$_(
                            // <dup-derive-paths>
                            [$_($_ derives)*]
                        ,)*]

                        // this will be populated with Derives that are NOT derives that
                        // could possibly come from this alias expansion,
                        // because we don't want to accidentally get duplicates
                        //
                        // <derive-paths>
                        []
                    }
                };

                ///////////////////////////////////////////////////////////////
                //
                // Entry point:
                //
                // - Recursively calls self until all aliases have been de-duplicated
                // - Then calls the inner alias if it exists. If it doesn't, it outputs all
                //   #[::core::derive(..)] macros and the final item in the <finish> step
                //
                ///////////////////////////////////////////////////////////////

                (
                    // <next-alias>
                    $_ next_alias:tt

                    // <next-alias-args>
                    $_ tt:tt

                    // <dup-derive-paths>
                    [$_ (
                        // <dup-derive-path>
                        [ $_ ($_ derives:tt)* ],
                    )*]
                ) => {
                    // BEGIN the de-duplication process
                    crate::derive_alias::$NAME! { #
                        // <next-alias>
                        $_ next_alias

                        // <next-alias-args>
                        $_ tt

                        // <dup-derive-paths>
                        [$_ (
                            // <dup-derive-path>
                            [$_($_ derives)*]
                        ,)*]

                        // De-duplicated derives will go in here
                        //
                        // <derive-paths>
                        []
                    }
                };

                ///////////////////////////////////////////////////////////////

                // entrypoint for creating alias
                { %
                    $_ attrs_before:tt

                    // head
                    [
                        [
                            $_($_ NextAlias:tt)*
                        ]

                        $_ NextAlias_args:tt
                    ]

                    // tail

                    $_(
                        [ $_($_ tail:tt)* ],
                    )*
                } => {
                    $_($_ NextAlias)* ! { %
                        $_ attrs_before

                        // tail
                        $_ NextAlias_args

                        // accumulator

                        $_(
                            [
                                $_($_ tail)*
                            ],
                        )*

                        $(
                            [
                                { $($derives_cfg)* }
                                $($derives)*
                            ],
                        )*
                    }
                };

                // %[
                //     [crate::derive_alias::Eq]
                //     [
                //         a
                //         $
                //         Everything!
                //         [{ all() } ::core ::marker ::Copy],
                //         [{ all() } ::core ::cmp ::PartialOrd],
                //         [{ all() } ::core ::default ::Default],
                //         [{ all() } ::core ::clone ::Clone],
                //         [{ all() } ::std ::hash ::Hash],
                //         [{ all() } ::core ::cmp ::Ord],
                //     ]
                // ]
                // BASE CASE: Reached end of the alias accumulation, create the alias
                { %
                    $_ attrs_before:tt

                    [ $_ ($_ tt:tt)* ]

                    //////// ACCUMULATOR: START

                    $_ ( [ $_($_ accumulated:tt)* ], ) *

                    //////// ACCUMULATOR: END
                } => {

                    // create the alias
                    $crate::__internal_derive_aliases_new_alias_with_externs! {
                        $_ attrs_before

                        $_ ( $_ tt )*

                        //////// ACCUMULATOR: START

                        $_ ( [ $_($_ accumulated)* ], ) *

                        $( [
                            { $($derives_cfg)* }
                            $($derives)*
                        ], )*

                        //////// ACCUMULATOR: END
                    }
                };


                /////////// All of these steps are the same, they just have

                (=
                    $_ attrs_before:tt

                    [
                        #[derive $_ derive_args:tt]
                        $_($_ item:tt)*
                    ]
                ) => {
                    ::derive_aliases::fold_attr! {
                        $_ attrs_before
                        $_ derive_args
                        [$_($_ item)*]
                    }
                };
                (=
                    $_ attrs_before:tt

                    [
                        #[derive_aliases::derive $_ derive_args:tt]
                        $_($_ item:tt)*
                    ]
                ) => {
                    ::derive_aliases::fold_attr! {
                        $_ attrs_before
                        $_ derive_args
                        [$_($_ item)*]
                    }
                };
                (=
                    $_ attrs_before:tt

                    [
                        #[::derive_aliases::derive $_ derive_args:tt]
                        $_($_ item:tt)*
                    ]
                ) => {
                    ::derive_aliases::fold_attr! {
                        $_ attrs_before
                        $_ derive_args
                        [$_($_ item)*]
                    }
                };

                // not a derive attribute, add it to the list

                (=
                    (
                        $_($_ attrs_before:tt)*
                    )

                    [
                        #[$_($_ attr:tt)*]
                        $_($_ item:tt)*
                    ]
                ) => {
                    crate::derive_alias::$NAME! { =
                        (
                            $_($_ attrs_before)*
                            #[$_($_ attr)*]
                        )

                        [
                            $_($_ item)*
                        ]
                    }
                };

                // no more attributes on item at ALL, emit item with all attributes
                //
                // THIS IS THE FINAL ARM.
                (=
                    $_ attrs:tt
                    $_ item:tt
                ) => {
                    $_ crate::output_tokens! { $_ attrs $_ item }
                };
            }
        }
    }
}

#[macro_export]
macro_rules! uwu {
    (=
        $attrs_before:tt

        [
            #[derive $derive_args:tt]
            $($item:tt)*
        ]
    ) => {
        ::derive_aliases::fold_attr! {
            $attrs_before
            $derive_args
            [$($item)*]
        }
    };
    (=
        $attrs_before:tt

        [
            #[derive_aliases::derive $derive_args:tt]
            $($item:tt)*
        ]
    ) => {
        ::derive_aliases::fold_attr! {
            $attrs_before
            $derive_args
            [$($item)*]
        }
    };
    (=
        $attrs_before:tt

        [
            #[::derive_aliases::derive $derive_args:tt]
            $($item:tt)*
        ]
    ) => {
        ::derive_aliases::fold_attr! {
            $_ attrs_before
            $_ derive_args
            [$_($_ item)*]
        }
    };

    // not a derive attribute, add it to the list

    (=
        (
            $($attrs_before:tt)*
        )

        [
            #[$($attr:tt)*]
            $($item:tt)*
        ]
    ) => {
        crate::derive_alias::$NAME! { =
            (
                $($attrs_before)*
                #[$($attr)*]
            )

            [
                $($item)*
            ]
        }
    };

    // no more attributes on item at ALL, emit item with all attributes
    //
    // THIS IS THE FINAL ARM.
    (=
        $attrs:tt
        $item:tt
    ) => {
        $_ crate::output_tokens! { $_ attrs $_ item }
    };
}

#[doc(hidden)]
#[cfg(not(feature = "__integration_test"))]
#[macro_export]
macro_rules! output_tokens {
    (
        (
            $($attrs:tt)*
        )

        [
            $($item:tt)*
        ]
    ) => {
        $($attrs)*
        $($item)*
    };
}

#[doc(hidden)]
#[cfg(feature = "__integration_test")]
#[macro_export]
macro_rules! output_tokens {
    (
        (
            $($attrs:tt)*
        )

        [
            $vis:vis $kw:ident $Name:ident
            $($item:tt)*
        ]
    ) => {
        $($attrs)*
        $vis $kw $Name $($item)*

        $Name! { [$($item)*] $($attrs)* }
    };
}

/// Tests the expansion of `derive_aliases::derive` macro.
#[cfg(feature = "__integration_test")]
#[macro_export]
#[doc(hidden)]
macro_rules! test {
    ($ident:ident $($expected_attr:tt)*) => {
        // expansion of `derive_aliases::derive` will call this macro.
        //
        // as an argument, this macro receives the attributes of the expansion.
        #[macro_export]
        macro_rules! $ident {
            ([$$($$item:tt)*]
                $($expected_attr)*
            ) => {
                impl $ident {
                    #[allow(nonstandard_style)]
                    const TEST_ATTR: &str = "";
                    #[allow(nonstandard_style)]
                    const TEST_ITEM: &str = "";
                }
            };
            ([$$($$item:tt)*]
                $$($$actual_attr:tt)*
            ) => {
                impl $ident {
                    #[allow(nonstandard_style)]
                    const TEST_ATTR: &str = stringify!($$($$actual_attr)*);
                    #[allow(nonstandard_style)]
                    const TEST_ITEM: &str = stringify!($$($$actual_attr)*);
                }
            };
        }

        #[test]
        #[allow(nonstandard_style)]
        fn $ident() {
            if !$ident::TEST_ATTR.is_empty() {
                let actual = ::itertools::Itertools::join(&mut $ident::TEST_ATTR.split_whitespace(), "");
                let actual = format!("{actual} struct x;");
                let actual = ::prettyplease::unparse(&::syn::parse_str(&actual).unwrap());
                let actual = ::itertools::Itertools::join(&mut actual.lines().take(actual.lines().count() - 1), "\n");

                let expected = ::itertools::Itertools::join(&mut stringify!($($expected_attr)*).split_whitespace(), "");
                let expected = format!("{expected} struct x;");
                let expected = ::prettyplease::unparse(&::syn::parse_str(&expected).unwrap());
                let expected = ::itertools::Itertools::join(&mut expected.lines().take(expected.lines().count() - 1), "\n");

                println!("{:⎯^80}\n\n{actual}\n", " ACTUAL ");

                println!("{:⎯^80}\n\n{expected}\n\n{:⎯^80}", " EXPECTED ", "");

                pretty_assertions::assert_str_eq!(
                    actual,
                    expected,
                    "derive alias expansion failed",
                );
            }
        }
    };
}

#[doc(hidden)]
#[macro_export]
macro_rules! forward_derives {
    (
        $attrs_before:tt
        [
            #[derive $derive_args:tt]
            $($item:tt)*
        ]
    ) => {
        ::derive_aliases::fold_attr!{
            $attrs_before
            $derive_args
            [$($item)*]
        }
    };
    (
        $attrs_before:tt
        [
            #[derive_aliases::derive $derive_args:tt]
            $($item:tt)*]
    ) => {
        ::derive_aliases::fold_attr!{
            $attrs_before
            $derive_args
            [$($item)*]
        }
    };
    (
        $attrs_before:tt
        [
            #[::derive_aliases::derive $derive_args:tt]
            $($item:tt)*
        ]
    ) => {
        ::derive_aliases::fold_attr!{
            $attrs_before
            $derive_args
            [$($item)*]
        }
    };
    (
        ($($attrs_before:tt)*)
        [#[$($attr:tt)*]$($item:tt)*]
    ) => {
        $crate::forward_derives!{
            ($($attrs_before)* #[$($attr)*])
            [$($item)*]
        }
    };
    ($attrs:tt $item:tt) => {
        $crate::output_tokens!{
            $attrs
            $item
        }
    };
}

#[doc(hidden)]
pub use derive_aliases_proc_macro::__internal_derive_aliases_new_alias_with_externs;
