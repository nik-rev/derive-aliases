Doesn't work:

```rust
::derive_aliases::fold_attr! {
    (
        #[::core::prelude::v1::derive(::serde::Serialize, ::serde::Deserialize, Debug)]
    )
    ()
    [
        #[serde(deny_unknown_fields)]
        #[derive(..Clone)]
        struct mixed_path_and_alias {}
    ]
}
```

Works:

```rust
::derive_aliases::fold_attr! {
    ()
    (..Lol)
    [
        #[serde(deny_unknown_fields)]
        #[derive(..Clone)]
        struct mixed_path_and_alias {}
    ]
}
```

With:

```rust
Lol = ::serde::Serialize, ::serde::Deserialize, ::std::fmt::Debug;
```
