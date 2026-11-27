-- Module:      Main
-- Description: Unit tests for overloaded-records
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for @overloaded-records@ package.
module Main
    ( main
    )
  where

import System.IO (IO, )

import Test.Tasty (TestTree, defaultMain, testGroup, )

import Tests.Data.OverloadedLabels qualified (tests)
import Tests.Data.OverloadedRecords qualified (tests)


main :: IO ()
main = defaultMain (testGroup "Tests.Data" tests)

tests :: [TestTree]
tests =
    [ testGroup "OverloadedLabels"
        Tests.Data.OverloadedLabels.tests

    , testGroup "OverloadedRecords"
        Tests.Data.OverloadedRecords.tests

    ]
