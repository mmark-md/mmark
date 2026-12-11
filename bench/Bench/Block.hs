module Bench.Block (benchmarks) where

import Lynceus

import Bench.Utils

-- | 'Text.MMark.parse' on documents of every kind of block.
benchmarks :: Group
benchmarks =
  group "block" (uncurry parsing <$> blocks)
