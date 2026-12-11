module Bench.Render (benchmarks) where

import Lynceus

import Bench.Utils

-- | 'Text.MMark.render' without extensions on documents of every kind of
-- block and inline.
benchmarks :: Group
benchmarks =
  group
    "render"
    [ repeated shape 1000 (rendered mempty) (document s)
    | (shape, s) <- blocks <> inlines
    ]
