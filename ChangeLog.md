# ChangeLog / ReleaseNotes

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog][], and this project adheres to
[Haskell Package Versioning Policy (PVP)][PVP].


## [Unreleased][]

_Currently unreleased changes, do not rely on current version number._


## [1.1.0.0][] - 2026-12-30

_Uploaded to [Hackage][] as [overloaded-records][]._

### Added

*   Smart constructor for `Label` values:

    ```haskell
    label :: Label label
    ```

    See also changes below for more information.

### Changed

*   Deprecating `Data.OverloadedLabels` module in favour of `Data.Label`.
    (**breaking change**)

*   Deprecating `Data.OverloadedRecords` module in favour of `Data.Record`.
    (**breaking change**)

*   Original `label` function was renamed to `asLabel` so that the original
    name can be reused. (**breaking change**)

*   Documentation improvements.


## [1.0.1.0][] - 2026-11-29

_Not uploaded to [Hackage][]._

### Added

*   Introduces the following functions in `Data.OverloadedLabels` module:

    ```haskell
    asLens
        :: forall s t a b f label
        .  (Functor f, IsLabel label ((a -> f b) -> s -> f t))
        => Label label
        -> ((a -> f b) -> s -> f t)
    ```

    ```haskell
    asLens'
        :: forall s a f label
        .  (Functor f, IsLabel label ((a -> f a) -> s -> f s))
        => Label label
        -> ((a -> f a) -> s -> f s)
    ```

    ```haskell
    sameLabelAs
        :: forall {k} (t :: k -> Type) (proxy :: k -> Type) (label :: k)
        .  t label -> proxy label -> t label
    ```

    ```haskell
    field :: forall r a label. HasField label r a => Label label -> r -> a
    ```

### Changed

*   Documentation improvements.


## [1.0.0.0][] - 2026-11-27

_Close to full rewrite. Not uploaded to [Hackage][]._

### Changed

*   Uses `GHC.Records` as a basis for overloaded records. Support for record
    updates dropped. (**breaking change**)

*   Uses new `GHC.OverloadedLabels.IsLabel` type class definition from
    `base ≥4.10`. (**breaking change**)

*   Unit tests switched to using `tasty`.

*   License and the `LICENSE` file updated to reflect removal of copied code.

### Removed

*   All code that was based on the original prototype implementation of
    overloaded record fields has been removed.


## [0.4.2.0][] - 2016-08-17

_Uploaded to [Hackage][] as [overloaded-records][]._

*   `Rec` instances for `Eq1`, `Ord1`, `Show1`, `Eq`, `Ord`, and `Show`.
    Instances for `Eq1`, `Ord1` and `Show1` are available only with
    transformers ==0.5.\* or with base >=4.9 (i.e. GHC >=8). (**new**)

*   Introducing `WrappedLensLike` data type along with a simplified type
    `WrappedLensLike'`. For each of these we have corresponding `lns` and `lns'`
    operation for unpacking `WrappedLensLike`. (**new**)

    ```haskell
    lns :: WrappedLensLike f s t a b -> (a -> f b) -> s -> f t
    lns' :: WrappedLensLike' f s a -> (a -> f a) -> s -> f s
    ```

*   Data type `Label (l :: Symbol)` that can be used to pass label value
    around. (**new**)

*   Instances for `fst`, `snd`, `thd` and `curry` fields for 11-tuples,
    12-tuples up to 15-tuples. (**new**)

*   Instances for `head` and `tail` fields for `NonEmpty` list. (**new**)

*   Instances for `HasField` and `ModifyField` `Rec context r` where `r` is
    monomorphic. This is just a poor man's instance, since its usability is
    very limited, but helpful in those special cases. Hopefully we will be able
    to find a way how to define overloaded records machinery for
    `Rec context r` in general. (**new**)

### Changed

*   Allowing fields\/accessors to occur in multiple data constructors by not
    creating duplicate instances, thanks to
    [Andy Morris](https://github.com/andy-morris). See
    [pull request #2](https://github.com/trskop/overloaded-records/pull/2).
    (**change**)


## 0.4.1.0 - 2016-04-03

_Uploaded to [Hackage][] as [overloaded-records][]._

### Added

*   Introducing `Getter` newtype along with `get` function. (**new**)

    ```haskell
    get :: Getter s a -> s -> a
    ```

*   Introducing `Rec` data type that allows passing polymorphic record along
    with its instances as a normal value. (**new**)

### Changed

*   Corrections and updates in documentation (**change**)


## 0.4.0.0 - 2016-04-01

_Uploaded to [Hackage][] as [overloaded-records][]._

### Added

*   Instances for tuples (i.e. `(a, b)`, `(a, b, c)`, ...) and lists (i.e.
    `[a]`). (**new**)

*   Aliases `HasField'` and `ModifyField'` that enforce `s = t` and `a = b`.
    This is similar to definitions like `Lens'`. Simplified versions of methods
    and functions are included using the same naming convention. (**new**)

*   Introducing `Setting` type alias for `Modifier` along with `setting`, which
    is an alternative to `set` operation. (**new**)

    ```haskell
    setting :: Setting a s t b -> Proxy a -> b -> s -> t
    ```

*   Introduced type family `R` that can be used to define more compact type
    signatures when mentioning multiple record fields in it. (**new**)

### Changed

*   Renamed `SetField` type class to `ModifyField`, it now contains following
    methods (**breaking change**):

    ```haskell
    modifyField :: Proxy# l -> (a -> b) -> s -> t
    setField :: Proxy# l -> s -> b -> t
    fieldLens :: Functor f => Proxy# l -> (a -> f b) -> s -> f t
    ```

*   Definitions from `Data.OverloadedRecords.TH` were moved to
    `Data.OverloadedRecords.TH.Internal`, so that API can be split in to stable
    and unstable (internal) API. (**change**)

*   `Setter` and `Setter'` changed to type aliases for `Modifier` type.
    (**breaking change**)

*   Changed order of arguments of functions `set` and `set'` (**breaking
    change**):

    ```haskell
    set :: Setter s t b -> b -> s -> t
    set' :: Setter' s a -> a -> s -> s
    ```


## 0.3.0.0 - 2016-03-02

_Uploaded to [Hackage][] as [overloaded-records][]._

### Added

*   Few simple unit tests. (**new**)

### Changed

*   Exposing previously hidden `FromArrow` and `IsFieldAccessor`. (**change**)

### Fixed

*   Fixed `defaultMakeFieldName`, which actually behaved correctly only in very
    few cases. (**bug fix**)

*   Added missing `HAVE_OVERLOADED_LABELS` macro, that actually allows us to
    use GHC's `IsLabel` on GHC >8. (**bug fix**)


## 0.2.0.0 - 2016-03-01

_Uploaded to [Hackage][] as [overloaded-records][]._

### Added

*   It is now possible to customize overloadedRecord\* family of functions with
    custom getter and setter implementation. (**new**)

*   More low-level template haskell functions for those cases when it is
    necessary to build your own higher-level ones, or when you need much more
    control over the result. (**new**)

### Changed

*   Function `overloadedRecords` renamed to `overloadedRecord`. There is also
    new `overloadedRecords` function, that behaves as `overloadedRecord`, but
    for multiple types at once. (**breaking change**)

*   Types and functions follow, hopefully, better naming conventions. (**change**)


## 0.1.0.0 - 2016-02-29

_First public release. Uploaded to [Hackage][] as [overloaded-records][]._



[Hackage]:
  http://hackage.haskell.org/
  "HackageDB (or just Hackage) is a collection of releases of Haskell packages."

[PVP]:
  https://pvp.haskell.org/
  "Haskell Package Versioning Policy"

[Keep a Changelog]:
  https://keepachangelog.com/en/1.0.0/
  "Keep a Changelog v1.0.0"

[overloaded-records]:
  http://hackage.haskell.org/package/overloaded-records
  "overloaded-records package on Hackage"

[Unreleased]: https://github.com/trskop/overloaded-records/compare/1.1.0.0...HEAD
[1.1.0.0]: https://github.com/trskop/overloaded-records/compare/1.0.1.0...1.1.0.0
[1.0.1.0]: https://github.com/trskop/overloaded-records/compare/1.0.0.0...1.0.1.0
[1.0.0.0]: https://github.com/trskop/overloaded-records/compare/0.4.2.0...1.0.0.0
[0.4.2.0]: https://github.com/trskop/overloaded-records/compare/0.4.1.0...0.4.2.0
[0.4.1.0]: https://github.com/trskop/overloaded-records/compare/0.4.0.0...0.4.1.0
[0.4.0.0]: https://github.com/trskop/overloaded-records/compare/0.3.0.0...0.4.0.0
[0.3.0.0]: https://github.com/trskop/overloaded-records/compare/0.2.0.0...0.3.0.0
[0.2.0.0]: https://github.com/trskop/overloaded-records/compare/0.1.0.0...0.2.0.0
[0.1.0.0]: https://github.com/trskop/overloaded-records/releases/tag/v0.0.1
