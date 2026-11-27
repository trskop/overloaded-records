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

import Test.Tasty (TestTree, )
import Test.Tasty.HUnit ((@?=), testCase, )

import Data.OverloadedLabels


tests :: [TestTree]
tests =
    [ testCase "labelToString" do
        labelToString @String #foo @?= "foo"

    , testCase "showsLabel" do
        showsLabel #foo "" @?= "#foo"

    , testCase "named" do
        named @String #foo @?= ("foo", X 42)

    ]

newtype X = X Word
  deriving stock (Eq, Show)

instance IsLabel "foo" X where
    fromLabel :: X
    fromLabel = X 42
