module Bench.Lift (benchmarks) where

import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Language.Haskell.TH.Syntax qualified as TH
import Lynceus

import Bench.Utils
import Text.URI qualified as URI

-- | The instances of 'TH.Lift', each on the values of its type that the
-- shapes hold.
benchmarks :: Group
benchmarks =
  group
    "lift"
    [ lifting "URI" uris,
      bench
        "URI liftTyped"
        (nfIO (traverse (fmap (deep . TH.unType) . typed) uris)),
      lifting "Authority" authorities,
      lifting "UserInfo" (mapMaybe URI.authUserInfo authorities),
      lifting "QueryParam" (concatMap URI.uriQuery uris),
      lifting "RText" (concatMap pathPieces uris)
    ]
  where
    pathPieces = maybe [] (NE.toList . snd) . URI.uriPath
    uris = uri . snd <$> shapes
    authorities = [x | Right x <- URI.uriAuthority <$> uris]
    typed = TH.examineCode . TH.liftTyped

-- | Measure lifting the values with the syntax trees that it builds.
lifting :: TH.Lift a => String -> [a] -> Bench
lifting name = bench name . nfIO . traverse (fmap deep . TH.lift)
