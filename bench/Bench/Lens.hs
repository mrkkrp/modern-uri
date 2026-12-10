{-# LANGUAGE OverloadedStrings #-}

module Bench.Lens (benchmarks) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData, deepseq)
import Data.Functor.Const
import Data.Functor.Identity
import Data.Maybe (fromJust)
import Data.Text (Text)
import Lynceus

import Bench.Utils
import Text.URI (RText, URI)
import Text.URI qualified as URI
import Text.URI.Lens qualified as L

-- | The optics of "Text.URI.Lens", each modifying or viewing the corpus.
benchmarks :: Group
benchmarks =
  group
    "lens"
    [ modifying "uriScheme" L.uriScheme (<|> Just scheme),
      modifying "uriAuthority" L.uriAuthority (either (Left . not) Right),
      modifying "uriPath" L.uriPath (<> [pathPiece]),
      viewing "isPathAbsolute" L.isPathAbsolute,
      modifying "uriQuery" L.uriQuery (<> [URI.QueryFlag queryKey]),
      modifying "uriFragment" L.uriFragment (<|> Just fragment),
      modifying
        "authUserInfo"
        (authority . L.authUserInfo)
        (<|> Just (URI.UserInfo username Nothing)),
      replacing "authHost" (authority . L.authHost) host,
      modifying "authPort" (authority . L.authPort) (<|> Just 443),
      replacing "uiUsername" (userInfo . L.uiUsername) username,
      modifying "uiPassword" (userInfo . L.uiPassword) (<|> Just password),
      replacing "_QueryFlag" (query . L._QueryFlag) queryKey,
      replacing
        "_QueryParam"
        (query . L._QueryParam)
        (queryKey, queryValue),
      viewing "queryFlag" (L.uriQuery . L.queryFlag (key "safe")),
      replacing
        "queryParam"
        (L.uriQuery . L.queryParam (key "q"))
        queryValue,
      bench "unRText" (nf (fmap (toListOf pathPieces)) uris),
      bench "rtextSpelling" (nf (fmap (toListOf spellings)) uris)
    ]
  where
    authority = L.uriAuthority . traverse
    userInfo = authority . L.authUserInfo . traverse
    query = L.uriQuery . traverse
    pathPieces = L.uriPath . traverse . L.unRText
    spellings = L.uriPath . traverse . L.rtextSpelling
    scheme = mk URI.mkScheme "https"
    host = mk URI.mkHost "example.org"
    username = URI.mkUsername "admin"
    password = URI.mkPassword "secret"
    pathPiece = URI.mkPathPiece "index.html"
    queryKey = key "flag"
    queryValue = URI.mkQueryValue "value"
    fragment = URI.mkFragment "top"
    key = URI.mkQueryKey

-- | Measure modifying the targets of an optic in every URI of the corpus.
modifying ::
  -- | Name of the benchmark
  String ->
  -- | Optic to measure
  ((a -> Identity a) -> URI -> Identity URI) ->
  -- | How to modify a target
  (a -> a) ->
  Bench
modifying name l f = bench name (nf (fmap (over l f)) uris)

-- | Like 'modifying', but replace every target after evaluating it, as a
-- modification that inspects the target does.
replacing ::
  NFData a =>
  -- | Name of the benchmark
  String ->
  -- | Optic to measure
  ((a -> Identity a) -> URI -> Identity URI) ->
  -- | What to replace a target with
  a ->
  Bench
replacing name l x = modifying name l (`deepseq` x)

-- | Measure viewing the target of a getter in every URI of the corpus.
viewing ::
  -- | Name of the benchmark
  String ->
  -- | Getter to measure
  ((Bool -> Const Bool Bool) -> URI -> Const Bool URI) ->
  Bench
viewing name l = bench name (nf (fmap (getConst . l Const)) uris)

-- | Modify the targets of an optic.
over :: ((a -> Identity a) -> s -> Identity s) -> (a -> a) -> s -> s
over l f = runIdentity . l (Identity . f)

-- | Collect the targets of a fold.
toListOf :: ((a -> Const [a] a) -> s -> Const [a] s) -> s -> [a]
toListOf l = getConst . l (\x -> Const [x])

-- | The corpus, parsed.
uris :: [URI]
uris = uri <$> corpus

-- | Apply a smart constructor to an input that it accepts.
mk :: (Text -> Maybe (RText l)) -> Text -> RText l
mk f = fromJust . f
