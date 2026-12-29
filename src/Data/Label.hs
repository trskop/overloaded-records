{-# LANGUAGE MagicHash #-}
-- |
-- Module:       $HEADER$
-- Description:  Overloaded labels
-- Copyright:    (c) 2016, 2026 Peter Trško
-- License:      BSD3
--
-- Maintainer:   peter.trsko@gmail.com
-- Stability:    experimental
-- Portability:  GHC specific language extensions.
--
-- __TL;DR__: Overloaded labels.
--
-- @since 1.1.0.0
module Data.Label
    (
    -- $top-level
      IsLabel(..)
    , fromLabel'

    -- * First-class label value
    , Label(..)
    , label
    , asLabel
    , asProxy
    , showsLabel
    , labelToString
    , unLabel
    , unLabelWith
    , unLabelWith'
    , sameLabelAs

    , tagged
    , named

    -- * Lenses
    -- $lenses
    , asLens
    , asLens'

    -- * Overloaded records
    -- $overloaded-records
    , field

    -- * Rebindable syntax
    -- $rebindable-syntax

    -- * Compatibility
    -- $compatibility

    -- * See also
    -- $see-also
    )
  where

import Data.Bool (Bool(True), )
import Data.Eq (Eq((==)), )
import Data.Function ((.), const, id, )
import Data.Functor (Functor, )
import Data.Int (Int, )
import Data.Kind (Type, )
import Data.Ord (Ord(compare), Ordering(EQ), )
import Data.Proxy (Proxy(Proxy), )
import Data.String (IsString, fromString, )
import Data.Type.Equality (type (~), )
import GHC.Exts (Proxy#, proxy#, )
import GHC.OverloadedLabels (IsLabel(fromLabel), )
import GHC.Records (HasField(getField), )
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal')
import Text.Show (Show(showsPrec), ShowS, showChar, showString, )

import Data.Tagged (Tagged(Tagged), )

{- HLINT ignore "Redundant lambda" -}


-- $top-level
--
-- #top-level#
--
-- `IsLabel` type class is defined in "GHC.OverloadedLabels" (@base ≥4.10@) and
-- is part of the plumbing of [@OverloadedLabels@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_labels.html).
--
-- When [@OverloadedLabels@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_labels.html)
-- is enabled, GHC recognises so called /overloaded label syntax/ @#label@.
-- Each such occurrence is then desugared into:
--
-- @
-- `fromLabel` \@\"label\" :: `IsLabel` \"label\" a => a
-- @
--
-- For more information regarding this functionality see documentation of
-- [@OverloadedLabels@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_labels.html).

-- | Same as `fromLabel`, but takes an explicit @label@ value as an argument.
--
-- @since 1.0.2.0
fromLabel' :: forall a label proxy. IsLabel label a => proxy label -> a
fromLabel' = \_ -> fromLabel @label

-- | Allows passing @label@ as a value.
--
-- One of the main purposes of this is to be able to:
--
-- * Delay selection of `IsLabel` instance by producing `Label` value that can
--   later be reapplied using functions like `unLabel`, and
--
-- * to avoid using `IsLabel` directly when it would interfere with existing
--   instances or prevent other valid and sensible instances to be defined.
--
-- To construct values of `Label` one of the following ways can be used:
--
-- *   Using `label` smart constructor with explicit type signature or using
--     [TypeApplications
--     ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/type_applications.html).
--     For example:
--
--     @
--     `label` :: `Label` \"label\"
--     @
--
--     @
--     `label` @\"label\"
--     @
--
-- *   Using /overloaded label syntax/ with explicit type signature. For
--     example:
--
--     @
--     \#label :: `Label` \"label\"
--     @
--
-- *   Using /overloaded label syntax/ in context where `Label` is implied by
--     context. For example:
--
--     @
--     `asLabel` \#label
--     @
--
-- *   Using `sameLabelAs` to \"copy\" type-level label value from another
--     type. For example:
--
--     @
--     `label` \``sameLabelAs`\` `Proxy` \"label\"
--     @
--
-- *   etc.
--
-- === Notes:
--
-- The reason why `Proxy` type is not used, at last not directly, is that
-- `Proxy` is a very general-purpose type and providing instances for it can
-- easily disrupt unrelated code. See also `asProxy` and `unLabelWith`
-- functions that allow `Proxy` to be used instead of `Label`.
--
-- @since 0.4.2.0
data Label (label :: Symbol)
    = Label (Proxy# label)
    -- ^ Construct a `MkLabel` by providing a corresponding unboxed proxy value
    -- (`Proxy#`).
    --
    -- __Notes:__
    --
    -- *   The reason for using `Proxy#` is that original implementation of
    --     `fromLabel` used it. While there is no reason not to change it, the
    --     decision on that was delayed for now. See also the /Compatibility/
    --     section in "Data.Label#compatibility" for details.
    --
    -- *   `Proxy#` is unboxed and has no runtime representation, making its
    --     use totally free. In other words, this is as if `Label` was defined
    --     as:
    --
    --     @
    --     data `Label` = `Label`
    --     @
    --
    -- __WARNING:__
    --
    -- Data constructor __may be changed or hidden in the future.__ Please,
    -- use `label` smart constructor or /overloaded label syntax/ to construct
    -- `Label` values instead of using the data constructor directly.

-- | @since 1.0.0.0
instance Eq (Label label) where
    (==) :: Label label -> Label label -> Bool
    _ == _ = True

-- | @since 1.0.0.0
instance Ord (Label label) where
    compare :: Label label -> Label label -> Ordering
    compare _ _ = EQ

-- | Represented as @\#«label»@. See also documentation of `showsLabel` as it
-- is used to implement this instance.
--
-- @since 0.4.2.0
instance KnownSymbol label => Show (Label label) where
    showsPrec :: Int -> Label label -> ShowS
    showsPrec _ = showsLabel

-- | @since 0.4.2.0
instance (label1 ~ label2) => IsLabel label1 (Label label2) where
    fromLabel :: Label label2
    fromLabel = Label (proxy# @label2)

-- | Combinator for use in manual `Show` instances to render `Label`. For
-- example:
--
-- @
-- data Foo lbl = Foo
--     { lbl :: `Label` lbl
--       {-…-}
--     }
--
-- -- Represented as \"Foo \#«lbl»\"…
-- instance `KnownSymbol` lbl => `Show` (Foo lbl) where
--     showsPrec d Foo{..} = `Text.Show.showParen` (d > 10)
--         $ `showString` \"Foo \" . `showsLabel` lbl
--         {-…-}
-- @
--
-- === __Usage examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> showsLabel #foo ""
-- "#foo"
--
-- @since 1.0.0.0
showsLabel :: KnownSymbol label => Label label -> ShowS
showsLabel l = showChar '#' . showString (unLabelWith' l symbolVal')

-- | Convert type level @label@ to a string.
--
-- >>> :set -XTypeApplications
-- >>> :set -XOverloadedLabels
-- >>> import Data.String (String)
-- >>> labelToString @String #foo
-- "foo"
--
-- @since 1.0.0.0
labelToString
    :: forall s label
    .  (KnownSymbol label, IsString s)
    => Label label -> s
labelToString (Label proxy) = fromString (symbolVal' proxy)

-- | Smart constructor for `Label` values.
--
-- @
-- `label` @\"foo\" :: `Label` \"foo\"
-- @
--
-- @
-- `label` \``sameLabelAs`\` `Proxy` @\"foo\" :: `Label` \"foo\"
-- @
--
-- === Notes:
--
-- *   Definition with the same name was introduced in version @1.0.0.0@ and
--     significantly changed in version @1.1.0.0@.
--
-- === __Usage examples:__
--
-- >>> :set -XTypeApplications
-- >>> label @"foo"
-- #foo
-- >>> label `sameLabelAs` Proxy @"foo"
-- #foo
--
-- @since 1.1.0.0
label :: forall label. Label label
label = Label proxy#

-- | Type restricted identity function for `Label`. Its main use case is to be
-- used as a constructor by selecting `IsLabel` instance for `Label` type
-- without needing to use type annotations or type applications. For example:
--
-- @
-- `asLabel` \#label :: `Label` \"label\"
-- @
--
-- === __Usage examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> :type asLabel #foo
-- asLabel #foo :: Label "foo"
-- >>> asLabel #foo
-- #foo
asLabel :: Label label -> Label label
asLabel = id

-- | Convert `Label` value to a `Proxy` value.
--
-- @
-- `asProxy` \#label :: `Proxy` \"label\"
-- @
--
-- === Properties:
--
-- Alternatively the following can be used instead of @asProxy@:
--
-- @
-- `Proxy` \``sameLabelAs`\` `asLabel` \#foo :: `Proxy` \"foo\"
-- @
--
-- === Notes:
--
-- Name was selected to not conflict with "Data.Proxy" (@base@ package) and
-- "Data.Tagged" (@tagged@ package).
--
-- === __Usage examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> :type asProxy #foo
-- asProxy #foo :: Proxy "foo"
-- >>> asProxy #foo
-- Proxy
--
-- @since 1.0.0.0
asProxy :: Label label -> Proxy label
asProxy _ = Proxy

-- | Same as `fromLabel`, or more specifically `fromLabel'`, but takes an
-- explicit `Label` data type as an argument.
--
-- Simplest way to see the difference is to just compare the relevant type
-- signatures:
--
-- @
-- `fromLabel` :: forall (label :: `Symbol`) a. `IsLabel` label a => a
-- `unLabel`   :: forall a (label :: `Symbol`). `IsLabel` label a => `Label` label -> a
-- @
--
-- Notice that order of type variables is also different, this is a more
-- convenient order when @label@ is applied as a value.
--
-- @since 0.4.2.0
unLabel :: forall a label. IsLabel label a => Label label -> a
unLabel = \_ -> fromLabel @label

-- | Interpret a `Label` value using a provided function.
--
-- @since 1.0.0.0
unLabelWith :: forall r label. Label label -> (Proxy label -> r) -> r
unLabelWith _ = \f -> f (Proxy @label)

-- | Interpret a `Label` value using a provided function. Similar to
-- `unLabelWith`, it just uses `Proxy#` instead of `Proxy`.
--
-- @since 1.0.0.0
unLabelWith' :: forall r label. Label label -> (Proxy# label -> r) -> r
unLabelWith' (Label proxy) = \f -> f proxy

-- | Type-restricted version of the `const` function specialised for
-- \"copying\" type-level argument.
--
-- Usually used as an infix operator (@x \``sameLabelAs`\` l@) and its type
-- will force the type-level tag of the first argument (@x@ variable) to have
-- the same type as the type-level tag of the second argument (@l@ variable).
--
-- @
-- `label` \`sameLabelAs\` `Proxy` \"foo\" :: `Label` \"foo\"
-- @
--
-- @
-- `Proxy` \`sameLabelAs\` `asLabel` \#foo :: `Proxy` \"foo\"
-- @
--
-- @
-- `Data.Functor.Const.Const` () \`sameLabelAs\` `asLabel` \#foo :: `Data.Functor.Const.Const` () \"foo\"
-- @
--
-- === Notes:
--
-- This function could have been made more specific, however, that would make
-- it less useful. The following is the more specific type signature:
--
-- @
-- forall (t :: `Symbol` -> `Type`) (label :: `Symbol`). t label -> `Label` label -> t label
-- @
--
-- === __See also:__
--
-- * @`Data.Proxy.asProxyTypeOf` :: a -> proxy a -> a@
--
-- * @`Data.Tagged.asTaggedTypeOf` :: forall {k} s tagged (b :: k). s -> tagged s b -> s@
--
-- @since 1.0.1.0
sameLabelAs
    :: forall {k} (t :: k -> Type) (proxy :: k -> Type) (label :: k)
    .  t label -> proxy label -> t label
sameLabelAs = const

-- | Similar in functionality as directly calling `fromLabel` except the result
-- is wrapped in `Tagged` with field name preserved in the form of a phantom
-- type.
--
-- @
-- `tagged` \#label :: `IsLabel` \"label\" a => `Tagged` \"label\" a
-- @
--
-- === __Usage examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> :set -XTypeApplications
-- >>> :set -Wno-orphans
-- >>> import Data.Tagged
-- >>> :type tagged #foo
-- tagged #foo :: IsLabel "foo" a => Tagged "foo" a
-- >>> instance IsLabel "foo" () where fromLabel = ()
-- >>> tagged #foo
-- Tagged ()
--
-- @since 1.0.0.0
tagged :: forall a label. IsLabel label a => Label label -> Tagged label a
tagged = Tagged . unLabel

-- | Similar in functionality as directly calling `fromLabel` except the result
-- also provides the label name as a string.
--
-- === Properties:
--
-- @
-- `Data.Tuple.fst` `.` `named` ≡ `labelToString`
-- `Data.Tuple.snd` `.` `named` ≡ `fromLabel`
-- @
--
-- === __Usage examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> :set -XTypeApplications
-- >>> :set -Wno-orphans
-- >>> import Data.Tagged
-- >>> :type named #foo
-- named #foo :: (IsString s, IsLabel "foo" a) => (s, a)
-- >>> :type named @String #foo
-- named @String #foo :: IsLabel "foo" a => (String, a)
-- >>> instance IsLabel "foo" () where fromLabel = ()
-- >>> named @String #foo
-- ("foo",())
--
-- @since 1.0.0.0
named
    :: forall s a label
    .  (IsLabel label a, KnownSymbol label, IsString s)
    => Label label
    -> (s, a)
named l = (labelToString l, unLabel l)

-- ----------------------------------------------------------------------------

-- $lenses
--
-- #lenses#
--
-- It is possible to use overloaded label syntax as lenses to access and
-- manipulate data. This module intentionally doesn't implement any
-- functionality for that purpose to avoid limiting possible uses.
--
-- Known package, that allows overloaded labels to be used as lenses, is the
-- [@generic-lens@ package
-- ](https://hackage-content.haskell.org/package/generic-lens). See its
-- @Data.Generics.Labels@ module for more information. Usage example:
--
-- @
-- {-\# LANGUAGE [DeriveGeneric](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/generics.html) \#-}
-- {-\# LANGUAGE [DerivingStrategies](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/deriving_strategies.html) \#-}
-- module Something.Foo
--     ( Foo(..)
--     )
--   where
--
-- import "GHC.Generics" (`GHC.Generics.Generic`)
-- import Data.Generics.Labels ({-instances only-})
--     -- From [generic-lens package](https://hackage.haskell.org/package/generic-lens)
--
--
-- data Foo = Foo
--     { foo :: `Data.Int.Int`
--       {-…-}
--     }
--   deriving stock `GHC.Generics.Generic`
--     -- There is no need to instantiate anything else. From now on #foo can
--     -- be used to access a lens for the foo field of Foo data type.
-- @
--
-- Using functions from the [@lens@ package
-- ](https://hackage.haskell.org/package/generic-lens) we can now do the
-- following:
--
-- >>> Foo 42 ^. #foo
-- 42
--
-- >>> set #foo 1 (Foo 42)
-- Foo {foo = 1}

-- | A type-restricted variant of `unLabel`. Its main use case is to be used to
-- select correct `IsLabel` instance for the specified `Label` without needing
-- to use type annotations or type applications.
--
-- `IsLabel` doesn't put any restrictions on how many instances it can have for
-- one specific label. It can make it harder to use specific instance in some
-- cases and lenses are a perfect example of this.
--
-- === Notes:
--
-- Name was selected to not conflict with the function of the same name
-- available in [@lens@ package](https://hackage.haskell.org/package/lens).
--
-- === __Usage examples:__
--
-- >>> :set -XDeriveGeneric
-- >>> :set -XDerivingStrategies
-- >>> :set -XOverloadedLabels
-- >>> import Data.Functor.Const
-- >>> import Data.Generics.Labels
-- >>> import GHC.Generics
-- >>> data X = X{foo :: Int} deriving stock (Generic, Show)
-- >>> :type asLens @X #foo
-- asLens @X #foo :: Functor f => (Int -> f Int) -> X -> f X
-- >>> getConst . asLens #foo Const $ X 42
-- 42
--
-- @since 1.0.1.0
asLens
    :: forall s t a b f label
    .  (Functor f, IsLabel label ((a -> f b) -> s -> f t))
    => Label label
    -> ((a -> f b) -> s -> f t)
asLens = unLabel

-- | A type-restricted variant of `asLens` where the type variables don't
-- change upon setting a value. For more details see documentation of `asLens`
-- as everything mentioned there applies here as well.
--
-- === __Alternatives:__
--
-- [@lens@ package](https://hackage.haskell.org/package/lens) provides few
-- functions for this purpose:
--
-- @
-- simple :: forall {k1} (a :: k1) k2 p (f :: k1 -> k2). p a (f a) -> p a (f a)
-- simple = id
--
-- simply :: forall {k} {k1} p (f :: k -> k1) (s :: k) (a :: k) r. (Optic' p f s a -> r) -> Optic' p f s a -> r
-- simply = id
-- @
--
-- Function @simple@ allows a more controlled way to choose which variables to
-- unify:
--
-- @
-- simple . `asLens` \#label,
--     :: (`Functor` f, `IsLabel` \"label\" ((a -> f b) -> s -> f s))
--     => (a -> f b) -> s -> f s
--
-- `asLens` \#label . simple
--     :: (`Functor` f, `IsLabel` \"label\" ((a -> f a) -> s -> f t))
--     => (a -> f a) -> s -> f t
-- @
--
-- The following one is equivalent to using `asLens'`:
--
-- @
-- simple . `asLens` \#label . simple
--     :: (`Functor` f, `IsLabel` \"label\" ((a -> f a) -> s -> f s))
--     => (a -> f a) -> s -> f s
-- @
--
-- On the other hand function @simply@ is useful in more specific situations:
--
-- @
-- (\\f -> simply f \#label)
--     :: (`Functor` f, `IsLabel` \"label\" ((a -> f a) -> s -> f s))
--     => (((a -> f a) -> s -> f s) -> r) -> r
-- @
--
-- Functions like @set@ and partially applied @(^.)@ can be used as @f@ in the
-- above example. That leads to the following:
--
-- @
-- simply set \#label
--     :: `IsLabel` \"label\" ((a -> `Data.Functor.Identity.Identity` a) -> s -> `Data.Functor.Identity.Identity` s)
--     => a -> s -> s
--
-- (\\s -> simply (s ^.) \#label)
--     :: `IsLabel` \"label\" ((r -> `Data.Functor.Const.Const` r r) -> s -> `Data.Functor.Const.Const` r s)
--     => s -> r
-- @
--
-- === Notes:
--
-- Naming convention follows the difference between @Lens@ and @Lens'@ types as
-- they are defined in the [@lens@ package
-- ](https://hackage.haskell.org/package/lens). Alternatively this could have
-- been named @asSimpleLens@, however, this module tries to keep all functions
-- that are just simple type restrictions close to the length of the original
-- function.
--
-- @since 1.0.1.0
asLens'
    :: forall s a f label
    .  (Functor f, IsLabel label ((a -> f a) -> s -> f s))
    => Label label
    -> ((a -> f a) -> s -> f s)
asLens' = unLabel

-- ----------------------------------------------------------------------------

-- $overloaded-records
--
-- #overloaded-records#
--
-- /Overloaded labels/ can be used to implement field accessors, in fact, that
-- was one of the original ideas behind /overloaded labels/, however, later
-- proposal introduced @OverloadedRecordDot@ language extension that provides
-- more convenient syntax.
--
-- Using `Label` for this purpose allows this to be
-- done without introducing a very troublesome instance:
--
-- @
-- {-\# OPTIONS_GHC [-Wno-orphans](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/using-warnings.html#ghc-flag-Worphans) \#-}
--
-- -- This instance is intentionally not provided by either by base or this
-- -- package as it would make it harder for other libraries to provide similar
-- -- instances.
-- --
-- -- It's here to illustrate the point mentioned above this code block.
-- instance `HasField` label r a => `IsLabel` label (r -> a) where
--     `fromLabel` :: r -> a
--     `fromLabel` = `getField`
-- @
--
-- As can be seen, from the above, such instance would significantly limit
-- usability of the /overloaded labels syntax/.
--
-- Comparing the following two examples should give a basic understanding of
-- how the actually provided interoperability works:
--
-- >>> :set -XOverloadedRecordDot
-- >>> data Foo = Foo {foo :: Int {-…-}}
-- >>> (Foo 42 {-…-}).foo
-- 42
--
-- >>> :set -XOverloadedLabels
-- >>> data Foo = Foo {foo :: Int {-…-}}
-- >>> field #foo (Foo 42 {-…-})
-- 42

-- | Variant of `getField` that allows `Label` as well as @OverloadedLabels@ to
-- be used to specify the field to access. See also `unLabel` for comparison.
--
-- @
-- field \#foo :: `HasField` \"foo\" r a => r -> a
-- @
--
-- @since 1.0.1.0
field :: forall r a label. HasField label r a => Label label -> r -> a
field = \_ -> getField @label

-- ----------------------------------------------------------------------------

-- $rebindable-syntax
--
-- #rebindable-syntax#
--
-- Note that if @RebindableSyntax@ language extension is enabled, the
-- desugaring of overloaded label syntax will make use of whatever @fromLabel@
-- is in scope.

-- ----------------------------------------------------------------------------

-- $compatibility
--
-- #compatibility#
--
-- == IsLabel type class
--
-- "GHC.OverloadedLabels" module as well as `IsLabel` type class were first
-- introduced in @base 4.9@, however, the definition changed in @base 4.10@.
-- The old definition was as follows:
--
-- @
-- class IsLabel x a where
--     fromLabel :: `Proxy#` x -> a
-- @
--
-- #compatibility-syntax#
--
-- == Overloaded labels syntax
--
-- More permissive use of @OverloadedLabels@ is available since GHC 9.6, any
-- non-empty double quoted string can be used as a label. The restriction that
-- the label must be a valid identifier has also been lifted.
--
-- Examples of newly allowed syntax:
--
-- [Leading capital letters]:
--     @\#Foo@ equivalant to @`fromLabel` \@\"Foo\"@
--
-- [Numeric characters]:
--     @\#3.14@ equivalent to @`fromLabel` \@\"3.14\"@
--
-- [Arbitrary strings]:
--     @\#\"Hello, World!\"@ equivalent to @`fromLabel` \@\"Hello, World!\"@
--
-- For more information see [GHC proposal /Unrestricted Overloaded Labels/
-- ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0170-unrestricted-overloadedlabels.rst).

-- ----------------------------------------------------------------------------

-- $see-also
--
-- #see-also#
--
-- * [GHC User’s Guide: 6.9.8. Overloaded labels
--   ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_labels.html)
--
-- * [GHC Proposals: Overloaded Record Fields
--   ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0023-overloaded-record-fields.rst)
--
-- * [GHC Proposals: Unrestricted Overloaded Labels
--   ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0170-unrestricted-overloadedlabels.rst)
--
-- * [GHC Wiki: overloaded labels
--   ](https://gitlab.haskell.org/ghc/ghc/-/wikis/records/overloaded-record-fields/overloaded-labels)
