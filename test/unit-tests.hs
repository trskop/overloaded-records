-- Module:      Main
-- Description: Unit tests for overloaded-records
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__: Unit tests for @overloaded-records@ package.
module Main
    ( main
    )
  where

import System.IO (IO, )

import Test.Tasty (TestTree, defaultMain, testGroup, )

import Tests.Data.Label qualified (tests)
import Tests.Data.Record qualified (tests)


main :: IO ()
main = defaultMain (testGroup "Tests" tests)

tests :: [TestTree]
tests =
    [ testGroup "Data.Label"
        Tests.Data.Label.tests

    , testGroup "Data.Record"
        Tests.Data.Record.tests

    ]
