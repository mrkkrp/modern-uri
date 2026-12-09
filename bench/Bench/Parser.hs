module Bench.Parser
  ( benchmarks,
    benchmarksBs,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Void
import Lynceus
import Text.Megaparsec

import Bench.Utils
import Text.URI (URI)
import Text.URI qualified as URI

-- | 'URI.parser' on every shape and failure, and 'URI.mkURI'.
benchmarks :: Group
benchmarks = parsing "parser" id URI.parser "mkURI" URI.mkURI

-- | 'URI.parserBs' on every shape and failure, and 'URI.mkURIBs'.
benchmarksBs :: Group
benchmarksBs =
  parsing "parserBs" TE.encodeUtf8 URI.parserBs "mkURIBs" URI.mkURIBs

-- | Measure a parser and the function that runs it.
parsing ::
  (Stream s, NFData (Token s)) =>
  -- | Name of the group
  String ->
  -- | How to make an input
  (Text -> s) ->
  -- | Parser to measure
  Parsec Void s URI ->
  -- | Name of the function that runs the parser
  String ->
  -- | Function that runs the parser
  (s -> Maybe URI) ->
  Group
parsing name make p mkName mk =
  group name $
    [accepting shape p (inputs s) | (shape, s) <- shapes]
      <> [rejecting reason p (inputs s) | (reason, s) <- failures]
      <> [ bench mkName (nf (fmap mk) (make <$> corpus)),
           bench (mkName <> " failure") (nf (fmap mk) failing)
         ]
  where
    inputs = replicate 100 . make
    failing = concat (replicate 100 (make . snd <$> failures))
{-# INLINE parsing #-}

-- | Measure a parser on inputs that it accepts.
accepting ::
  (Stream s, NFData a) =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parsec Void s a ->
  -- | Inputs
  [s] ->
  Bench
accepting name p = bench name . nf (fmap run)
  where
    run s =
      case parse (p <* eof) "" s of
        Left _ -> error (name <> ": the parser fails")
        Right x -> x
{-# INLINE accepting #-}

-- | Measure a parser on inputs that it rejects, including the errors that
-- it reports.
rejecting ::
  (Stream s, NFData (Token s)) =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parsec Void s a ->
  -- | Inputs
  [s] ->
  Bench
rejecting name p = bench name . nf (fmap run)
  where
    run s =
      case parse (p <* eof) "" s of
        Left bundle -> bundleErrors bundle
        Right _ -> error (name <> ": the parser succeeds")
{-# INLINE rejecting #-}
