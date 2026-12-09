{-# LANGUAGE DataKinds #-}

module Bench.Arbitrary (benchmarks) where

import Control.DeepSeq (NFData)
import Lynceus
import Test.QuickCheck (Arbitrary (..), Gen, vectorOf)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import Text.URI
  ( Authority,
    QueryParam,
    RText,
    RTextLabel (..),
    URI,
    UserInfo,
  )

-- | The 'Arbitrary' instances, each generating values from a fixed seed.
benchmarks :: Group
benchmarks =
  group
    "arbitrary"
    [ generating "URI" (arbitrary :: Gen URI),
      generating "Authority" (arbitrary :: Gen Authority),
      generating "UserInfo" (arbitrary :: Gen UserInfo),
      generating "QueryParam" (arbitrary :: Gen QueryParam),
      generating "RText Scheme" (arbitrary :: Gen (RText 'Scheme)),
      generating "RText Host" (arbitrary :: Gen (RText 'Host)),
      generating "RText Username" (arbitrary :: Gen (RText 'Username)),
      generating "RText Password" (arbitrary :: Gen (RText 'Password)),
      generating "RText PathPiece" (arbitrary :: Gen (RText 'PathPiece)),
      generating "RText QueryKey" (arbitrary :: Gen (RText 'QueryKey)),
      generating "RText QueryValue" (arbitrary :: Gen (RText 'QueryValue)),
      generating "RText Fragment" (arbitrary :: Gen (RText 'Fragment))
    ]

-- | Measure a generator by the values that it generates from a fixed seed
-- at a fixed size.
generating ::
  NFData a =>
  -- | Name of the benchmark
  String ->
  -- | Generator to measure
  Gen a ->
  Bench
generating name g =
  bench name (nf (\seed -> unGen (vectorOf 100 g) (mkQCGen seed) 30) 0)
