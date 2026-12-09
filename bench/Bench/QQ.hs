module Bench.QQ (benchmarks) where

import Data.Data (Data)
import Data.Text qualified as T
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax (Q, runQ)
import Lynceus

import Bench.Utils
import Text.URI.QQ qualified as QQ

-- | The quasi-quoters of "Text.URI.QQ", run as the compiler runs them.
benchmarks :: Group
benchmarks =
  group
    "qq"
    [ quoting "uri" (quoteExp QQ.uri) uris,
      quoting "uri pattern" (quotePat QQ.uri) uris,
      quoting
        "scheme"
        (quoteExp QQ.scheme)
        (repeated ["http", "HTTPS", "svn+ssh"]),
      quoting
        "host"
        (quoteExp QQ.host)
        (repeated ["example.com", "[2001:db8::ff00:42:8329]", "пример.рф"]),
      quoting
        "username"
        (quoteExp QQ.username)
        (repeated ["mark", "anonymous"]),
      quoting
        "password"
        (quoteExp QQ.password)
        (repeated ["", "secret"]),
      quoting
        "pathPiece"
        (quoteExp QQ.pathPiece)
        (repeated ["docs", "café"]),
      quoting
        "queryKey"
        (quoteExp QQ.queryKey)
        (repeated ["q", "utm_source"]),
      quoting
        "queryValue"
        (quoteExp QQ.queryValue)
        (repeated ["", "modern uri"]),
      quoting
        "fragment"
        (quoteExp QQ.fragment)
        (repeated ["", "section-3.2.1"])
    ]
  where
    uris = T.unpack . snd <$> shapes
    repeated = take 100 . cycle

-- | Measure a quotation on the inputs with the syntax trees that it builds.
quoting ::
  Data a =>
  -- | Name of the benchmark
  String ->
  -- | Quotation to measure
  (String -> Q a) ->
  -- | Inputs
  [String] ->
  Bench
quoting name f =
  bench name . nfIO . traverse (fmap deep . runQ . f)
