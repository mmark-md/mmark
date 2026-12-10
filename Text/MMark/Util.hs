{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      :  Text.MMark.Util
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Misc utilities.
--
-- @since 0.0.8.0
module Text.MMark.Util
  ( asPlainText,
    headerId,
    headerFragment,
  )
where

import Data.Char (isAlphaNum, isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Text.URI (URI (..))
import Text.URI qualified as URI

import Text.MMark.Internal.Type

-- | Convert a non-empty collection of 'Inline's into their plain text
-- representation. This is used e.g. to render image descriptions.
--
-- @since 0.0.8.0
asPlainText :: NonEmpty Inline -> Text
asPlainText = foldMap $ \case
  Plain _ txt -> txt
  LineBreak _ -> "\n"
  Emphasis _ xs -> asPlainText xs
  Strong _ xs -> asPlainText xs
  Strikeout _ xs -> asPlainText xs
  Subscript _ xs -> asPlainText xs
  Superscript _ xs -> asPlainText xs
  CodeSpan _ txt -> txt
  Link _ xs _ _ -> asPlainText xs
  Image _ xs _ _ -> asPlainText xs

-- | Generate the value of the id attribute for a given header. This is used
-- during rendering and also can be used to get the id of a header for
-- linking to it in extensions.
--
-- See also: 'headerFragment'.
--
-- @since 0.0.8.0
headerId :: NonEmpty Inline -> Text
headerId =
  T.intercalate "-"
    . T.words
    . T.filter (\x -> isAlphaNum x || isSpace x)
    . T.toLower
    . asPlainText

-- | Generate a 'URI' containing only a fragment from its textual
-- representation. Useful for getting a URL from the id of a header.
--
-- @since 0.0.8.0
headerFragment :: Text -> URI
headerFragment fragment =
  URI
    { uriScheme = Nothing,
      uriAuthority = Left False,
      uriPath = [],
      uriQuery = [],
      uriFragment = Just (URI.mkFragment fragment)
    }
