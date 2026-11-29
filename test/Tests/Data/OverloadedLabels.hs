{-# LANGUAGE DerivingStrategies #-}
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
import Data.String (String, )
import Data.Word (Word, )
import Text.Show (Show, )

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

    ]

newtype X = X Word
  deriving stock (Eq, Show)

instance IsLabel "foo" X where
    fromLabel :: X
    fromLabel = X 42
