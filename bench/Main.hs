module Main (main) where

import Lynceus

import Bench.Arbitrary qualified as Arbitrary
import Bench.Instance qualified as Instance
import Bench.Lens qualified as Lens
import Bench.Lift qualified as Lift
import Bench.Parser qualified as Parser
import Bench.QQ qualified as QQ
import Bench.RText qualified as RText
import Bench.Render qualified as Render
import Bench.Resolution qualified as Resolution

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ Parser.benchmarks,
      Parser.benchmarksBs,
      Render.benchmarks,
      Render.benchmarksBs,
      Render.benchmarksStr,
      Resolution.benchmarks,
      RText.benchmarks,
      Lens.benchmarks,
      Instance.benchmarks,
      Lift.benchmarks,
      QQ.benchmarks,
      Arbitrary.benchmarks
    ]
