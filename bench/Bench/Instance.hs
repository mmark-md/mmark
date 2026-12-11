module Bench.Instance (benchmarks) where

import Control.DeepSeq (rnf)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty qualified as NE
import Data.Semigroup (sconcat)
import Lynceus

import Bench.Utils
import Text.MMark.Trans qualified as Trans

-- | The instances of the types that make up a document.
benchmarks :: Group
benchmarks =
  group
    "instance"
    [ bench "NFData MMark" (whnf rnf docs),
      bench "Show MMark" (nf (fmap show) docs),
      bench "Eq Block" (nf (uncurry (zipWith (==))) (blocks', blocks')),
      bench "Ord Block" (nf (uncurry (zipWith compare)) (blocks', blocks')),
      bench "Show Block" (nf (fmap show) blocks'),
      bench "Functor Block" (nf (fmap (fmap NE.head)) blocks'),
      bench "Foldable Block" (nf (fmap (length . toList)) blocks'),
      bench
        "Traversable Block"
        (nf (fmap (runIdentity . traverse Identity)) blocks'),
      bench "Semigroup Span" (nf sconcat (NE.fromList spans))
    ]
  where
    docs = replicate 10 (document everything)
    blocks' = nestedBlocks (document everything)
    spans = Trans.inlineSpan <$> allInlines (document everything)
