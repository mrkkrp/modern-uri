{-# LANGUAGE OverloadedStrings #-}

module Bench.RText (benchmarks) where

import Data.Text (Text)
import Lynceus

import Text.URI (RText)
import Text.URI qualified as URI

-- | The smart constructors of refined text on inputs that they accept and
-- reject.
benchmarks :: Group
benchmarks =
  group
    "rtext"
    [ constructing
        "mkScheme"
        URI.mkScheme
        ["http", "HTTPS", "svn+ssh", "coap+tcp", "z39.50r", "ms-settings"],
      constructing
        "mkScheme failure"
        URI.mkScheme
        ["", "1password", "http:"],
      constructing
        "mkHost"
        URI.mkHost
        ["example.com", "WWW.Example.COM", "192.168.0.1", "a.b-c.d_e~f"],
      constructing
        "mkHost IPv6"
        URI.mkHost
        [ "[::1]",
          "[2001:db8::ff00:42:8329]",
          "[2001:DB8:85A3:0:0:8A2E:370:7334]",
          "[fe80::]",
          "[::]",
          "[::ffff:192.0.2.128]"
        ],
      constructing
        "mkHost IPvFuture"
        URI.mkHost
        ["[v7.fe80::a+en1]", "[vF.Some-Thing:1]"],
      constructing
        "mkHost unicode"
        URI.mkHost
        ["пример.рф", "bücher.example", "例え.テスト"],
      constructing
        "mkHost failure"
        URI.mkHost
        ["exa mple.com", "[::1", "[1::2::3]", "host/path"],
      constructing "mkUsername" URI.mkUsername ["mark", "anonymous", "ü@:"],
      constructing "mkUsername failure" URI.mkUsername [""],
      constructing "mkPassword" URI.mkPassword ["", "secret", "p@ss:wörd"],
      constructing "mkPathPiece" URI.mkPathPiece ["docs", "café", "a b"],
      constructing "mkPathPiece failure" URI.mkPathPiece [""],
      constructing "mkQueryKey" URI.mkQueryKey ["q", "utm_source", "ключ"],
      constructing "mkQueryKey failure" URI.mkQueryKey [""],
      constructing "mkQueryValue" URI.mkQueryValue ["", "modern uri", "&="],
      constructing "mkFragment" URI.mkFragment ["", "section-3.2.1", "§"]
    ]

-- | Measure a smart constructor on the inputs, repeated.
constructing ::
  -- | Name of the benchmark
  String ->
  -- | Smart constructor to measure
  (Text -> Maybe (RText l)) ->
  -- | Inputs
  [Text] ->
  Bench
constructing name f = bench name . nf (fmap f) . take 1000 . cycle
