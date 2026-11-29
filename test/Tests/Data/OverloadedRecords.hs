{-# LANGUAGE OverloadedRecordDot #-}
-- |
-- Module:      Tests.Data.OverloadedRecords
-- Description: Unit tests for Data.OverloadedRecords module
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for "Data.OverloadedRecords" module.
module Tests.Data.OverloadedRecords
    ( tests
    )
  where

import Data.Word (Word, )

import Test.Tasty (TestTree, )
import Test.Tasty.HUnit ((@?=), testCase, )

import Data.OverloadedRecords


-- Notes: A lot of these unit tests are actually also checking if code compiles
-- properly. This is because most of the functionality is on type level.

tests :: [TestTree]
tests =
    [ testCase "Example (1)" do
        toTriple (V3 1 2 3) @?= (1, 2, 3 :: Word)

    ]

data V3 a = V3
    { x :: a
    , y :: a
    , z :: a
    }

toTriple :: HasFields r ["x" ::: a, "y" ::: a, "z" ::: a] => r -> (a, a, a)
toTriple r = (r.x, r.y, r.z)
