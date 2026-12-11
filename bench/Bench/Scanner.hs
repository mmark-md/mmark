{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Bench.Scanner (benchmarks) where

import Control.Foldl qualified as L
import Data.IORef
import Lynceus

import Bench.Utils
import Text.MMark qualified as MMark
import Text.MMark.Trans (Block (..), Bni)

-- | Scanners of a document that has every kind of block and inline, and
-- the projection of its YAML block.
benchmarks :: Group
benchmarks =
  group
    "scanner"
    [ repeated "runScanner" 100 (MMark.runScanner counts) doc,
      bench "runScannerM" . withSetupWhnf (newIORef (0 :: Int)) $ \ref ->
        nfIO (MMark.runScannerM (countsM ref) doc),
      repeated "projectYaml" 1000 MMark.projectYaml doc,
      repeated "projectYaml without YAML" 1000 MMark.projectYaml plain
    ]
  where
    doc = document everything
    plain = document "Text."

-- | The number of blocks, of headings, and of code blocks.
counts :: L.Fold Bni (Int, Int, Int)
counts =
  (,,)
    <$> L.length
    <*> MMark.scanner 0 (\n x -> if heading x then n + 1 else n)
    <*> L.prefilter code L.length
  where
    code = \case
      CodeBlock{} -> True
      _ -> False

-- | 'counts' along with a count of the blocks that is kept in a mutable
-- reference as well.
countsM :: IORef Int -> L.FoldM IO Bni (Int, (Int, Int, Int))
countsM ref =
  (,)
    <$> MMark.scannerM (pure 0) step
    <*> L.generalize counts
  where
    step n _ = (n + 1) <$ modifyIORef' ref (+ 1)

-- | Whether a block is a heading.
heading :: Bni -> Bool
heading = \case
  Heading1{} -> True
  Heading2{} -> True
  Heading3{} -> True
  Heading4{} -> True
  Heading5{} -> True
  Heading6{} -> True
  _ -> False
