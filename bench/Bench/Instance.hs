{-# LANGUAGE OverloadedStrings #-}

module Bench.Instance (benchmarks) where

import Control.DeepSeq (rnf)
import Control.Exception (Exception (..), SomeException)
import Control.Monad (void)
import Data.Hashable (hash)
import Data.Text.Encoding qualified as TE
import Lynceus

import Bench.Utils
import Text.URI qualified as URI

-- | The instances of 'URI.URI' and of the exceptions that the library
-- throws.
benchmarks :: Group
benchmarks =
  group
    "instance"
    [ bench "Eq" (nf (uncurry (zipWith (==))) (uris, uri <$> corpus)),
      bench "Ord" (nf (fmap (uncurry compare)) pairs),
      bench "Hashable" (nf (fmap hash) uris),
      bench "NFData" (whnf rnf uris),
      bench "Show" (nf (fmap show) uris),
      bench
        "Exception ParseException"
        (nf (fmap displayException) parseExceptions),
      bench
        "Exception ParseExceptionBs"
        (nf (fmap displayException) parseExceptionsBs),
      bench
        "Exception RTextException"
        (nf (fmap displayException) rtextExceptions)
    ]
  where
    uris = uri <$> corpus
    pairs = [(x, y) | x <- shapeURIs, y <- shapeURIs]
    shapeURIs = uri . snd <$> shapes
    parseExceptions :: [URI.ParseException]
    parseExceptions = thrown (URI.mkURI <$> inputs)
    parseExceptionsBs :: [URI.ParseExceptionBs]
    parseExceptionsBs = thrown (URI.mkURIBs . TE.encodeUtf8 <$> inputs)
    inputs = concat (replicate 25 (snd <$> failures))
    rtextExceptions :: [URI.RTextException]
    rtextExceptions =
      thrown . concat . replicate 100 $
        [ void (URI.mkScheme "1password"),
          void (URI.mkHost "exa mple.com"),
          void (URI.mkUsername ""),
          void (URI.mkPathPiece ""),
          void (URI.mkQueryKey "")
        ]

-- | The exceptions of the given type that the computations throw.
thrown :: Exception e => [Either SomeException a] -> [e]
thrown xs = [e | Left x <- xs, Just e <- [fromException x]]
