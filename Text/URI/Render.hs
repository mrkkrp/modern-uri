{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      :  Text.URI.Render
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- URI renderers, an internal module.
module Text.URI.Render
  ( render,
    render',
    renderBs,
    renderBs',
    renderStr,
    renderStr',
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (intersperse)
import qualified Data.Semigroup as S
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TLB
import qualified Data.Text.Lazy.Builder.Int as TLB
import Numeric (showInt)

import Text.URI.Types

----------------------------------------------------------------------------
-- High-level wrappers

-- | Render a given 'URI' value as strict 'Text'.
render :: URI -> Text
render = TL.toStrict . TLB.toLazyText . render'

-- | Render a given 'URI' value as a 'TLB.Builder'.
render' :: URI -> TLB.Builder
render' = genericRender

-- | Render a given 'URI' value as a strict 'ByteString'.
renderBs :: URI -> ByteString
renderBs = BL.toStrict . BB.toLazyByteString . renderBs'

-- | Render a given 'URI' value as a 'BB.Builder'.
renderBs' :: URI -> BB.Builder
renderBs' = genericRender

-- | Render a given 'URI' value as a 'String'.
--
-- @since 0.0.2.0
renderStr :: URI -> String
renderStr = ($ []) . renderStr'

-- | Render a given 'URI' value as 'ShowS'.
--
-- @since 0.0.2.0
renderStr' :: URI -> ShowS
renderStr' = toShowS . genericRender

----------------------------------------------------------------------------
-- Output

-- | What the renders produce.
class (Monoid b, IsString b) => Output b where
  -- | Render a number.
  outputWord :: Word -> b

  -- | Render text, which is ASCII since it is spelled as in a URI.
  outputText :: Text -> b

instance Output TLB.Builder where
  outputWord = TLB.decimal
  {-# INLINE outputWord #-}
  outputText = TLB.fromText
  {-# INLINE outputText #-}

instance Output BB.Builder where
  outputWord = BB.wordDec
  {-# INLINE outputWord #-}
  outputText = BB.byteString . TE.encodeUtf8
  {-# INLINE outputText #-}

instance Output DString where
  outputWord = DString . showInt
  {-# INLINE outputWord #-}
  outputText = fromString . T.unpack
  {-# INLINE outputText #-}

renderText :: Output b => RText l -> b
renderText (RText _ spelling) = outputText spelling
{-# INLINE renderText #-}

----------------------------------------------------------------------------
-- Generic render

genericRender :: Output b => URI -> b
genericRender uri@URI{..} =
  mconcat
    [ rJust rScheme uriScheme,
      rJust rAuthority (either (const Nothing) Just uriAuthority),
      rAbsPathSlash uriAuthority uriPath,
      rPath (encodedPath uri),
      rQuery uriQuery,
      rJust rFragment uriFragment
    ]
{-# INLINE genericRender #-}

rJust :: Monoid m => (a -> m) -> Maybe a -> m
rJust = maybe mempty

rScheme :: Output b => RText 'Scheme -> b
rScheme = (<> ":") . renderText
{-# INLINE rScheme #-}

rAuthority :: Output b => Authority -> b
rAuthority Authority{..} =
  mconcat
    [ "//",
      rJust rUserInfo authUserInfo,
      renderText authHost,
      rJust ((":" <>) . outputWord) authPort
    ]
{-# INLINE rAuthority #-}

rUserInfo :: Output b => UserInfo -> b
rUserInfo UserInfo{..} =
  mconcat
    [ renderText uiUsername,
      rJust ((":" <>) . renderText) uiPassword,
      "@"
    ]
{-# INLINE rUserInfo #-}

rAbsPathSlash :: Output b => Either Bool a -> [RText 'PathPiece] -> b
rAbsPathSlash (Right _) [] = mempty
rAbsPathSlash (Right _) (_ : _) = "/"
rAbsPathSlash (Left isAbsolute) ps
  -- Without an authority, a path must not begin with two slashes, which
  -- would make it an authority, nor a relative one with a slash.
  | x : _ : _ <- ps, T.null (unRText x) = if isAbsolute then "/./" else "./"
  | isAbsolute = "/"
  | otherwise = mempty
{-# INLINE rAbsPathSlash #-}

rPath :: Output b => [RText 'PathPiece] -> b
rPath ps = mconcat (intersperse "/" (renderText <$> ps))
{-# INLINE rPath #-}

rQuery :: Output b => [QueryParam] -> b
rQuery = \case
  [] -> mempty
  qs -> "?" <> mconcat (intersperse "&" (rQueryParam <$> qs))
{-# INLINE rQuery #-}

rQueryParam :: Output b => QueryParam -> b
rQueryParam = \case
  QueryFlag flag -> renderText flag
  QueryParam k v -> renderText k <> "=" <> renderText v
{-# INLINE rQueryParam #-}

rFragment :: Output b => RText 'Fragment -> b
rFragment = ("#" <>) . renderText
{-# INLINE rFragment #-}

----------------------------------------------------------------------------
-- DString

newtype DString = DString{toShowS :: ShowS}

instance S.Semigroup DString where
  DString a <> DString b = DString (a . b)

instance Monoid DString where
  mempty = DString id
  mappend = (S.<>)

instance IsString DString where
  fromString str = DString (str ++)
