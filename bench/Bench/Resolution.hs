{-# LANGUAGE OverloadedStrings #-}

module Bench.Resolution (benchmarks) where

import Data.Text (Text)
import Lynceus

import Bench.Utils
import Text.URI qualified as URI

-- | 'URI.relativeTo' on the examples of RFC 3986 and on other bases,
-- 'URI.makeAbsolute', and 'URI.appendPath'.
benchmarks :: Group
benchmarks =
  group
    "resolution"
    [ bench "relativeTo normal" (nf (fmap (`URI.relativeTo` base)) normal),
      bench
        "relativeTo abnormal"
        (nf (fmap (`URI.relativeTo` base)) abnormal),
      bench
        "relativeTo other bases"
        (nf (fmap (uncurry URI.relativeTo)) others),
      bench
        "relativeTo relative base"
        (nf (fmap (`URI.relativeTo` relativeBase)) normal),
      bench
        "makeAbsolute"
        (nf (fmap (URI.makeAbsolute scheme)) (uri <$> corpus)),
      bench
        "appendPath"
        (nf (fmap (URI.appendPath pieces)) (uri <$> corpus))
    ]
  where
    base = uri "http://a/b/c/d;p?q"
    relativeBase = uri "//a/b/c/d;p?q"
    scheme = either (error . show) id (URI.mkScheme "https")
    pieces = either (error . show) id (traverse URI.mkPathPiece ["a", "b"])
    normal = references normalExamples
    abnormal = references abnormalExamples
    references = concat . replicate 100 . fmap uri
    others =
      concat . replicate 25 $
        [(uri r, uri b) | b <- otherBases, r <- normalExamples]

-- | Bases with a trailing slash, without a path, and without an authority.
otherBases :: [Text]
otherBases = ["http://a/b/c/", "http://a", "file:/a/b", "urn:example:a"]

-- | The references of the normal examples of section 5.4.1 of RFC 3986.
normalExamples :: [Text]
normalExamples =
  [ "g:h",
    "g",
    "./g",
    "g/",
    "/g",
    "//g",
    "?y",
    "g?y",
    "#s",
    "g#s",
    "g?y#s",
    ";x",
    "g;x",
    "g;x?y#s",
    "",
    ".",
    "./",
    "..",
    "../",
    "../g",
    "../..",
    "../../",
    "../../g"
  ]

-- | The references of the abnormal examples of section 5.4.2 of RFC 3986.
abnormalExamples :: [Text]
abnormalExamples =
  [ "../../../g",
    "../../../../g",
    "/./g",
    "/../g",
    "g.",
    ".g",
    "g..",
    "..g",
    "./../g",
    "./g/.",
    "g/./h",
    "g/../h",
    "g;x=1/./y",
    "g;x=1/../y",
    "g?y/./x",
    "g?y/../x",
    "g#s/./x",
    "g#s/../x",
    "http:g"
  ]
