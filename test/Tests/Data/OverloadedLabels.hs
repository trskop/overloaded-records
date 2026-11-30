{-# LANGUAGE OverloadedLabels #-}
-- |
-- Module:      Tests.Data.OverloadedLabels
-- Description: Unit tests for Data.OverloadedLabels module
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for "Data.OverloadedLabels" module.
module Tests.Data.OverloadedLabels
    ( tests
    )
  where

import Data.Eq (Eq, )
import Data.Function ((.), )
import Data.Functor.Const (Const(Const, getConst), )
import Data.Functor.Identity (Identity(Identity, runIdentity), )
import Data.String (String, )
import Data.Word (Word, )
import GHC.Generics (Generic, )
import Text.Show (Show, )

import Data.Generics.Labels () -- Instances only
import Data.Tagged (Tagged(Tagged), )
import Test.Tasty (TestTree, )
import Test.Tasty.HUnit ((@?=), testCase, )

import Data.OverloadedLabels


-- Notes: A lot of these unit tests are actually also checking if code compiles
-- properly. This is because most of the functionality is on type level.

tests :: [TestTree]
tests =
    [ testCase "labelToString" do
        labelToString @String #foo @?= "foo"

    , testCase "showsLabel" do
        showsLabel #foo "" @?= "#foo"

    , testCase "named" do
        named @String #foo @?= ("foo", X 42)

    , testCase "tagged" do
        tagged #foo @?= Tagged (X 42)

    , testCase "unLabel" do
        unLabel #foo @?= X 42

    , testCase "field" do
        field #foo (Y 42) @?= 42

    , testCase "asLens" do
        get (asLens #foo) (Y 42) @?= 42
        set (asLens #foo) (Y 42) 255 @?= Y 255

    , testCase "asLens'" do
        get (asLens' #foo) (Y 42) @?= 42
        set (asLens' #foo) (Y 42) 255 @?= Y 255

    ]

newtype X = X Word
  deriving stock (Eq, Show)

instance IsLabel "foo" X where
    fromLabel :: X
    fromLabel = X 42

-- | Intentionally no IsLabel instance. This data type is for testing
-- interoperability with `HasField`.
newtype Y = Y{foo :: Word}
  deriving stock (Eq, Generic, Show)

get :: ((a -> Const a b) -> s -> Const a t) -> s -> a
get l = getConst . l Const

set :: ((a -> Identity b) -> s -> Identity t) -> s -> b -> t
set l s b = runIdentity (l (\_ -> Identity b) s)
