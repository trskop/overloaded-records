-- |
-- Module:       $HEADER$
-- Description:  Overloaded records and overloaded record dot
-- Copyright:    (c) 2016, 2024-2026 Peter Trško
-- License:      BSD3
--
-- Maintainer:   peter.trsko@gmail.com
-- Stability:    experimental
-- Portability:  GHC specific language extensions.
--
-- __TL;DR__: Overloaded records and overloaded record dot.
--
-- @since 1.1.0.0
module Data.Record
    (
    -- $top-level
      HasField(..)
    , type (:::)
    , type HasFields

    -- * Rebindable syntax
    -- $rebindable-syntax

    -- * Overloaded record update
    -- $overloaded-record-update

    -- * See also
    -- $see-also
    )
  where

import Data.Kind (Constraint, Type, )
import GHC.Records (HasField(getField), )


-- $top-level
--
-- #top-level#
--
-- `HasField` is defined in "GHC.Records" (@base ≥4.10@) and is part of the
-- plumbing of [@OverloadedRecordDot@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_dot.html).
-- Instances for `HasField` type class are derived automatically by the
-- compiler.
--
-- When @OverloadedRecordDot@ language extension is enabled, GHC recognises so
-- called /overloaded record dot syntax/ @r.field@. Each such occurrence is
-- then desugared into:
--
-- @
-- `getField` \@\"field\" r :: `HasField` \"field\" r a => a
-- @
--
-- It's also possible to use @(.field)@ syntax which is equivalent to:
--
-- @
-- \\r -> r.field
-- @
--
-- For more information regarding this functionality see documentation of
-- [@OverloadedRecordDot@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_dot.html).

-- | Synonym for a type-level tuple constructor.
--
-- >>> :kind "foo" ::: ()
-- "foo" ::: () :: (Symbol, Type)
type (:::) :: k₀ -> k₁ -> (k₀, k₁)
type (:::) = '(,)

-- | Simplified constraint to listing many `HasField` constraints individually.
--
-- This type family can be used as the following:
--
-- @
-- `HasFields` r '[\"x\" `:::` a, \"y\" `:::` a, \"z\" `:::` a]
-- @
--
-- Instead of using `HasField` multiple times like in the following example:
--
-- @
-- (`HasField` r \"x\" a, `HasField` r \"y\" a, `HasField` r \"z\" a)
-- @
--
-- The following data type illustrates what can be used as the @r@ type above:
--
-- @
-- data V3 a = V3
--     { x :: a
--     , y :: a
--     , z :: a
--     }
-- @
--
-- === __Usage examples:__
--
-- @
-- toTriplet
--     :: `HasFields` r '[\"x\" `:::` a, \"y\" `:::` a, \"z\" `:::` a]
--     => r
--     -> (a, a, a)
-- toTriplet r = (r.x, r.y, r.z)
-- @
--
-- >>> data V3 a = V3 {x :: a, y :: a, z :: a}
-- >>> toTriplet (V3 1 2 3 :: V3 Int)
-- (1,2,3)
--
-- @since 1.0.0.0
type HasFields :: Type -> [(k, Type)] -> Constraint
type family HasFields r ctx where
    HasFields r ('(field, a) ': xs) = (HasField field r a, HasFields r xs)
    HasFields r '[]                 = ()

-- ----------------------------------------------------------------------------

-- $rebindable-syntax
--
-- #rebindable-syntax#
--
-- When [@RebindableSyntax@ language extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/rebindable_syntax.html)
-- is enabled, the desugaring of /overloaded record dot syntax/ will make use
-- of whatever @getField@ is in scope.

-- ----------------------------------------------------------------------------

-- $overloaded-record-update
--
-- #overloaded-record-update#
--
-- GHC currently provides an experimental [@OverloadedRecordUpdate@ language
-- extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_update.html),
-- however, it is not advised to use this extension at the moment.
--
-- For more information see documentation of [@OverloadedRecordUpdate@ language
-- extension
-- ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_update.html).

-- ----------------------------------------------------------------------------

-- $see-also
--
-- #see-also#
--
-- * [GHC User’s Guide: 6.5.9. Record field selector polymorphism
--   ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/hasfield.html)
--
-- * [GHC User’s Guide: 6.5.10. Overloaded record dot
--   ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_dot.html)
--
-- * [GHC User’s Guide: 5.2. Warnings and sanity-checking:
--   @-Woperator-whitespace@
--   ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/using-warnings.html#ghc-flag-Woperator-whitespace-ext-conflict)
--
-- * [GHC Proposals: Overloaded Record Fields
--   ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0023-overloaded-record-fields.rst)
--
-- * [GHC Proposals: Record Dot Syntax
--   ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0282-record-dot-syntax.rst)
--
-- * [GHC Proposals: Whitespace-sensitive operator parsing
--   ](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0229-whitespace-bang-patterns.rst)
--
-- * [GHC Wiki: overloaded record fields
--   ](https://gitlab.haskell.org/ghc/ghc/-/wikis/records/overloaded-record-fields)
