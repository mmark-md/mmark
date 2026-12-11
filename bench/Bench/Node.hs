module Bench.Node (benchmarks) where

import Data.Foldable (toList)
import Lynceus

import Bench.Utils
import Text.MMark.Trans (Span (..))
import Text.MMark.Trans qualified as Trans

-- | The functions on the blocks and inlines of a document that has every
-- kind of them.
benchmarks :: Group
benchmarks =
  group
    "node"
    [ repeated "asPlainText" 10 (fmap Trans.asPlainText) contents,
      repeated "headerId" 10 (fmap Trans.headerId) contents,
      repeated "headerFragment" 10 (fmap Trans.headerFragment) ids,
      repeated "spanStart" 10 (fmap spanStart) spans,
      repeated "spanEnd" 10 (fmap spanEnd) spans,
      repeated "spanUnion" 10 (foldr1 Trans.spanUnion) spans,
      repeated "blockSpan" 10 (fmap Trans.blockSpan) blocks',
      repeated "setBlockSpan" 10 (fmap (Trans.setBlockSpan spn)) blocks',
      repeated "inlineSpan" 10 (fmap Trans.inlineSpan) inlines',
      repeated "setInlineSpan" 10 (fmap (Trans.setInlineSpan spn)) inlines'
    ]
  where
    doc = document everything
    contents = concatMap toList (topBlocks doc)
    ids = Trans.headerId <$> contents
    spans = Trans.inlineSpan <$> inlines'
    blocks' = nestedBlocks doc
    inlines' = allInlines doc
    spn = Span 0 1
