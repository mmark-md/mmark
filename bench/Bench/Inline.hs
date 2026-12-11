module Bench.Inline (benchmarks) where

import Lynceus

import Bench.Utils

-- | 'Text.MMark.parse' on paragraphs of every kind of inline.
benchmarks :: Group
benchmarks =
  group "inline" (uncurry parsing <$> inlines)
