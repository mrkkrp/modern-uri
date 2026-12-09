module Bench.Render
  ( benchmarks,
    benchmarksBs,
    benchmarksStr,
  )
where

import Control.DeepSeq (NFData)
import Data.ByteString.Builder qualified as BB
import Data.Text.Lazy.Builder qualified as TLB
import Lynceus

import Bench.Utils
import Text.URI (URI)
import Text.URI qualified as URI

-- | 'URI.render' on every shape, and 'URI.render'' on all of them at once.
benchmarks :: Group
benchmarks =
  rendering "render" URI.render $
    TLB.toLazyText . foldMap (\x -> URI.render' x <> TLB.singleton '\n')

-- | 'URI.renderBs' on every shape, and 'URI.renderBs'' on all of them at
-- once.
benchmarksBs :: Group
benchmarksBs =
  rendering "renderBs" URI.renderBs $
    BB.toLazyByteString . foldMap (\x -> URI.renderBs' x <> BB.char7 '\n')

-- | 'URI.renderStr' on every shape, and 'URI.renderStr'' on all of them at
-- once.
benchmarksStr :: Group
benchmarksStr =
  rendering "renderStr" URI.renderStr $
    foldr (\x -> URI.renderStr' x . ('\n' :)) ""

-- | Measure a render on every shape and its builder on the corpus.
rendering ::
  (NFData a, NFData b) =>
  -- | Name of the render
  String ->
  -- | Render to measure
  (URI -> a) ->
  -- | How to render the corpus with the builder
  ([URI] -> b) ->
  Group
rendering name render renderAll =
  group name $
    [ bench shape (nf (fmap render) (replicate 100 (uri s)))
    | (shape, s) <- shapes
    ]
      <> [bench (name <> "'") (nf renderAll (uri <$> corpus))]
{-# INLINE rendering #-}
