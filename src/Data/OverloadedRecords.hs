{-# OPTIONS_GHC -Wno-missing-import-lists #-}
-- |
-- Module:       $HEADER$
-- Description:  (DEPRECATED) Overloaded records and overloaded record dot
-- Copyright:    (c) 2016, 2024-2026 Peter Trško
-- License:      BSD3
--
-- Maintainer:   peter.trsko@gmail.com
-- Stability:    experimental
-- Portability:  GHC specific language extensions.
--
-- __TL;DR__: Overloaded records and overloaded record dot.
module Data.OverloadedRecords
    {-# DEPRECATED "Use \"Data.Record\" instead." #-}
    ( module Data.Record
    )
  where

import Data.Record
