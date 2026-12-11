{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Bench.Trans (benchmarks) where

import Control.Monad ((>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Data (toConstr)
import Data.Foldable (traverse_)
import Data.IORef
import Data.Text qualified as T
import Lynceus
import Text.Megaparsec (errorBundlePretty)

import Bench.Utils
import Text.MMark (MMark)
import Text.MMark qualified as MMark
import Text.MMark.Trans (Block (..), Bni, Inline (..), Trans, TransT)
import Text.MMark.Trans qualified as Trans

-- | Transformations and checks of a document that has every kind of block
-- and inline, and the errors that they report.
benchmarks :: Group
benchmarks =
  group
    "trans"
    [ repeated "bottomUpBlocks" 10 (MMark.runTrans bottomUpBlocks) doc,
      repeated "topDownBlocks" 10 (MMark.runTrans topDownBlocks) doc,
      repeated "bottomUpInlines" 10 (MMark.runTrans bottomUpInlines) doc,
      repeated "topDownInlines" 10 (MMark.runTrans topDownInlines) doc,
      repeated
        "composed"
        10
        (MMark.runTrans (bottomUpBlocks >=> topDownInlines))
        doc,
      repeated "report" 10 (failed . MMark.runTrans reporting) doc,
      repeated "abort" 10 (failed . MMark.runTrans aborting) doc,
      repeated "runCheck" 10 (failed . MMark.runCheck (checks doc)) doc,
      bench "runTransM" . withSetupWhnf (newIORef (0 :: Int)) $ \ref ->
        nfIO (MMark.runTransM (Trans.bottomUpInlines (counted ref)) doc),
      bench "runCheckM" . withSetupWhnf (newIORef (0 :: Int)) $ \ref ->
        nfIO (MMark.runCheckM (lift (tick ref) >> checks doc) doc)
    ]
  where
    doc = document everything
    bottomUpBlocks = Trans.bottomUpBlocks demote
    topDownBlocks = Trans.topDownBlocks demote
    bottomUpInlines = Trans.bottomUpInlines shout
    topDownInlines = Trans.topDownInlines shout
    reporting = Trans.bottomUpInlines reportLinks
    aborting = Trans.bottomUpInlines (reportLinks >=> abortImages)
    failed = either errorBundlePretty (const "")

-- | Demote every heading by a level, the sixth one aside.
demote :: Bni -> Trans Bni
demote = \case
  Heading1 spn x -> pure (Heading2 spn x)
  Heading2 spn x -> pure (Heading3 spn x)
  Heading3 spn x -> pure (Heading4 spn x)
  Heading4 spn x -> pure (Heading5 spn x)
  Heading5 spn x -> pure (Heading6 spn x)
  other -> pure other

-- | Put all the plain text in upper case.
shout :: Inline -> Trans Inline
shout = \case
  Plain spn txt -> pure (Plain spn (T.toUpper txt))
  other -> pure other

-- | Report every link.
reportLinks :: Inline -> Trans Inline
reportLinks = \case
  x@(Link spn _ _ _) -> x <$ Trans.report spn "a link"
  other -> pure other

-- | Give up on the document at the first image.
abortImages :: Inline -> Trans Inline
abortImages = \case
  Image spn _ _ _ -> Trans.abort spn "an image"
  other -> pure other

-- | Report every block of a document with the name of its constructor.
checks :: Monad m => MMark -> TransT m ()
checks = traverse_ reportBlock . nestedBlocks
  where
    reportBlock x =
      Trans.report (Trans.blockSpan x) (T.pack (show (toConstr x)))

-- | Count an inline.
counted :: IORef Int -> Inline -> TransT IO Inline
counted ref x = x <$ liftIO (tick ref)

-- | Add one to a counter.
tick :: IORef Int -> IO ()
tick ref = modifyIORef' ref (+ 1)
