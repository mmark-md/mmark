module Main (main) where

import Lynceus

import Bench.Block qualified as Block
import Bench.Document qualified as Document
import Bench.Extension qualified as Extension
import Bench.Failure qualified as Failure
import Bench.Inline qualified as Inline
import Bench.Instance qualified as Instance
import Bench.Node qualified as Node
import Bench.Render qualified as Render
import Bench.Scanner qualified as Scanner
import Bench.Trans qualified as Trans

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ Block.benchmarks,
      Inline.benchmarks,
      Failure.benchmarks,
      Render.benchmarks,
      Extension.benchmarks,
      Trans.benchmarks,
      Scanner.benchmarks,
      Node.benchmarks,
      Instance.benchmarks,
      Document.benchmarks
    ]
