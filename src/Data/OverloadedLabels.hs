{-# LANGUAGE MagicHash #-}
-- |
-- Module:       $HEADER$
-- Description:  Overloaded labels
-- Copyright:    (c) 2016, 2026, Peter Trško
-- License:      BSD3
--
-- Maintainer:   peter.trsko@gmail.com
-- Stability:    experimental
-- Portability:  GHC specific language extensions.
--
-- __TL;DR__: Overloaded labels
module Data.OverloadedLabels
    (
    -- $top-level

    -- * See also
    -- $see-also

    -- * Lenses
    -- $lenses

    -- * Overloaded labels
      IsLabel(..)

    -- * First-class label value
    , Label(..)
    , label
    , asProxy
    , showsLabel
    , labelToString
    , unLabel
    , unLabelWith
    , unLabelWith'

    , tagged
    , named

    -- * Compatibility
    -- $compatibility
    )
  where

import Data.Bool (Bool(True), )
import Data.Eq (Eq((==)), )
import Data.Function ((.), id, )
import Data.Int (Int, )
import Data.Ord (Ord(compare), Ordering(EQ), )
import Data.Proxy (Proxy(Proxy), )
import Data.String (IsString, fromString, )
import Data.Type.Equality (type (~), )
import GHC.Exts (Proxy#, proxy#, )
import GHC.OverloadedLabels (IsLabel(fromLabel), )
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal')
import Text.Show (Show(showsPrec), ShowS, showChar, showString, )

import Data.Tagged (Tagged(Tagged), )

{- HLINT ignore "Redundant lambda" -}


-- $top-level
--
-- #top-level#
--
-- `IsLabel` type class is defined in "GHC.OverloadedLabels" (@base ≥4.10@) and
-- is part of the plumbing of @OverloadedLabels@ language extension.
--
-- When @OverloadedLabels@ language extension is enabled, GHC recognises so
-- called /overloaded label syntax/ @#label@. Each such occurrence is then
-- desugared into:
--
-- @
-- `fromLabel` \@\"label\" :: `IsLabel` \"label\" a => a
-- @
--
-- Note that if @RebindableSyntax@ language extension is enabled, the
-- desugaring of overloaded label syntax will make use of whatever @fromLabel@
-- is in scope.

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
-- @Data.Generics.Labels@ module for more information.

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

-- | Allows passing @label@ as a value.
--
-- One of the main purposes of this is to be able to:
--
-- * delay selection of `IsLabel` instance by producing `Label` value that can
--   later be reapplied using functions like `unLabel` and
--
-- * to be able to define `Label` instances to avoid using `IsLabel` directly
--   when it would interfere with existing instances.
--
-- /Overloaded labels syntax/ can be used to construct values of `Label`:
--
-- @
-- `label` \#label :: `Label`
-- @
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
    -- ^ Construct a `Label` by providing a corresponding unboxed proxy value
    -- (`Proxy#`).
    --
    -- __Notes:__
    --
    -- The reason for using `Proxy#` is that original implementation of
    -- `fromLabel` used it. While there is no reason not to change it, the
    -- decision on that was delayed for now. See also compatibility section in
    -- "Data.OverloadedLabels#compatibility" for details.
    --
    -- __WARNING__:
    --
    -- Data constructor __may be changed or hidden in the future.__ Please,
    -- use /overloaded label syntax/ to construct `Label` values instead of
    -- using the data constructor directly.

-- | @since 1.0.0.0
instance Eq (Label label) where
    (==) :: Label label -> Label label -> Bool
    _ == _ = True

-- | @since 1.0.0.0
instance Ord (Label label) where
    compare :: Label label -> Label label -> Ordering
    compare _ _ = EQ

-- | Represented as @\#«label»@
--
-- @since 0.4.2.0
instance KnownSymbol label => Show (Label label) where
    showsPrec :: Int -> Label label -> ShowS
    showsPrec _ = showsLabel

-- | @since 0.4.2.0
instance (label1 ~ label2) => IsLabel label1 (Label label2) where
    fromLabel :: Label label2
    fromLabel = Label (proxy# @label2)

-- | Combinator for use in manual `Show` instances to render `Label`.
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
    . (KnownSymbol label, IsString s) => Label label -> s
labelToString (Label proxy) = fromString (symbolVal' proxy)

-- | Type restricted identity function for `Label`. Its main use case is to be
-- used as a constructor by selecting `IsLabel` instance for `Label` type
-- without needing to use type annotations or type applications. For example:
--
-- @
-- label \#label :: `Label` \"label\"
-- @
--
-- === __Examples:__
--
-- >>> :set -XOverloadedLabels
-- >>> :type label #foo
-- label #foo :: Label "foo"
-- >>> label #foo
-- #foo
--
-- @since 1.0.0.0
label :: Label label -> Label label
label = id

-- | Convert `Label` value to a `Proxy` value.
--
-- @
-- asProxy \#label :: `Proxy` \"label\"
-- @
--
-- === Notes:
--
-- Name was selected to not conflict with "Data.Proxy" (@base@ package) and
-- "Data.Tagged" (@tagged@ package).
--
-- === __Examples:__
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

-- | Same as `fromLabel`, but takes an explicit `Label` data type as an
-- argument.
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

-- | Similar in functionality as directly calling `fromLabel` except the result
-- is wrapped in `Tagged` with field name preserved in the form of a phantom
-- type.
--
-- @
-- tagged \#label :: `IsLabel` \"label\" a => `Tagged` \"label\" a
-- @
--
-- === __Examples:__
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
-- `Data.Tuple.fst` `.` named ≡ `labelToString`
-- `Data.Tuple.snd` `.` named ≡ `fromLabel`
-- @
--
-- === __Examples:__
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
