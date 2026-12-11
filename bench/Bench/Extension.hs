{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Bench.Extension (benchmarks) where

import Data.Text qualified as T
import Lucid
import Lynceus

import Bench.Utils
import Text.MMark.Render (Block (..), Inline (..), RenderExtension)
import Text.MMark.Render qualified as Render

-- | 'Text.MMark.render' with render extensions on a document that has
-- every kind of block and inline.
benchmarks :: Group
benchmarks =
  group
    "extension"
    [ repeated "blockRender" 10 (rendered headingTitles) doc,
      repeated "inlineRender" 10 (rendered emphasisClasses) doc,
      repeated "several" 10 (rendered several) doc
    ]
  where
    doc = document everything
    several =
      mconcat [headingTitles, emphasisClasses, linkTargets, codeLanguages]

-- | Give every heading a title attribute with its plain text.
headingTitles :: RenderExtension
headingTitles = Render.blockRender $ \old -> \case
  Heading1 spn (ois, html) ->
    with (old (Heading1 spn (ois, html))) [title_ (title ois)]
  Heading2 spn (ois, html) ->
    with (old (Heading2 spn (ois, html))) [title_ (title ois)]
  other -> old other
  where
    title = Render.asPlainText . Render.getOis

-- | Give every emphasis a class.
emphasisClasses :: RenderExtension
emphasisClasses = Render.inlineRender $ \old -> \case
  x@Emphasis{} -> with (old x) [class_ "emphasis"]
  x@Strong{} -> with (old x) [class_ "strong"]
  other -> old other

-- | Open every link in a new tab.
linkTargets :: RenderExtension
linkTargets = Render.inlineRender $ \old -> \case
  x@Link{} -> with (old x) [target_ "_blank"]
  other -> old other

-- | Wrap every code block that has an info string in a labelled element.
codeLanguages :: RenderExtension
codeLanguages = Render.blockRender $ \old -> \case
  x@(CodeBlock _ (Just info) _) ->
    div_ [data_ "language" (T.toLower info)] (old x) >> Render.newline
  other -> old other
