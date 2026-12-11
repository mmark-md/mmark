module Bench.Failure (benchmarks) where

import Data.Text (Text)
import Lynceus
import Text.Megaparsec (errorBundlePretty)

import Bench.Utils
import Text.MMark qualified as MMark

-- | 'MMark.parse' on documents that it rejects, including the rendering of
-- the errors.
benchmarks :: Group
benchmarks =
  group
    "failure"
    [repeated reason 100 (reported reason) s | (reason, s) <- failures]

-- | The errors that the parser reports on a document, rendered.
reported :: String -> Text -> String
reported reason s =
  case MMark.parse "" s of
    Left bundle -> errorBundlePretty bundle
    Right _ -> error (reason <> ": the parser succeeds")
