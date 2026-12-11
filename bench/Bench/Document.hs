module Bench.Document (benchmarks) where

import Data.Text.IO qualified as T
import Lynceus

import Bench.Utils
import Text.MMark qualified as MMark

-- | 'MMark.parse' and 'Text.MMark.render' on the realistic documents that
-- the test suite checks.
benchmarks :: Group
benchmarks =
  group
    "document"
    [ parsingFile "comprehensive" "data/comprehensive.md",
      renderingFile "comprehensive" "data/comprehensive.md",
      parsingFile "table" "data/table.md",
      renderingFile "table" "data/table.md"
    ]
  where
    parsingFile name path =
      bench (name <> " parse") . withSetup (T.readFile path) $
        nf (MMark.parse path)
    renderingFile name path =
      bench (name <> " render") . withSetup (document <$> T.readFile path) $
        nf (rendered mempty)
