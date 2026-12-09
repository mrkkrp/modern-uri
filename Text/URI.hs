{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      :  Text.URI
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- This is a modern library for working with URIs as per RFC 3986:
--
-- <https://tools.ietf.org/html/rfc3986>
--
-- This module is intended to be imported qualified, e.g.:
--
-- > import Text.URI (URI)
-- > import qualified Text.URI as URI
--
-- See also "Text.URI.Lens" for lens, prisms, and traversals; see
-- "Text.URI.QQ" for quasi-quoters for compile-time validation of URIs and
-- refined text components.
module Text.URI
  ( -- * Data types
    URI (..),
    mkURI,
    mkURIBs,
    emptyURI,
    makeAbsolute,
    isPathAbsolute,
    relativeTo,
    Authority (..),
    UserInfo (..),
    QueryParam (..),
    ParseException (..),
    ParseExceptionBs (..),

    -- * Refined text
    -- $rtext
    RText,
    RTextLabel (..),
    mkScheme,
    mkHost,
    mkUsername,
    mkPassword,
    mkPathPiece,
    mkQueryKey,
    mkQueryValue,
    mkFragment,
    unRText,
    RTextException (..),

    -- * Parsing
    -- $parsing
    parser,
    parserBs,

    -- * Rendering
    -- $rendering
    render,
    render',
    renderBs,
    renderBs',
    renderStr,
    renderStr',
  )
where

import Data.Maybe (isJust)
import qualified Data.Text as T

import Text.URI.Parser.ByteString
import Text.URI.Parser.Text
import Text.URI.Render
import Text.URI.Types

-- | The empty 'URI'.
--
-- @since 0.2.1.0
emptyURI :: URI
emptyURI =
  URI
    { uriScheme = Nothing,
      uriAuthority = Left False,
      uriPath = [],
      uriQuery = [],
      uriFragment = Nothing
    }

-- $rtext
--
-- Refined text values can only be created by using the smart constructors
-- listed below, such as 'mkScheme'. This eliminates the possibility of
-- having an invalid component in 'URI' which could invalidate the whole
-- 'URI'.
--
-- Note that the refined text 'RText' type is labelled at the type level
-- with 'RTextLabel's, which see.
--
-- When an invalid 'Data.Text.Text' value is passed to a smart constructor,
-- it rejects it by throwing the 'RTextException'. Remember that the 'Maybe'
-- datatype is also an instance of 'Control.Monad.Catch.MonadThrow', and so
-- one could as well use the smart constructors in the 'Maybe' monad.

-- $parsing
--
-- The input you feed into the parsers must be a valid URI as per RFC 3986,
-- that is, its components should be percent-encoded where necessary.
--
-- The parsers accept every URI reference of RFC 3986 that a 'URI' can
-- represent, which leaves out those with percent-encoded bytes that are
-- not UTF-8, since components are 'Data.Text.Text', with a host that
-- percent-encodes an ASCII character 'mkHost' does not accept, and with a
-- port that does not fit in 'Word'.
--
-- A parsed component keeps how the input spells its reserved characters,
-- since RFC 3986 does not let a reserved character stand for its
-- percent-encoding, so the renders write them back as they were.

-- $rendering
--
-- Rendering functions take care of constructing correct 'URI'
-- representation as per RFC 3986, that is, percent-encoding will be applied
-- when necessary automatically.

-- | @'relativeTo' reference base@ makes the @reference@ 'URI' absolute by
-- resolving it against the @base@ 'URI'.
--
-- If the base 'URI' is not absolute itself (that is, it has no scheme),
-- this function returns 'Nothing'.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-5.2>.
--
-- @since 0.2.0.0
relativeTo ::
  -- | Reference 'URI' to make absolute
  URI ->
  -- | Base 'URI'
  URI ->
  -- | The target 'URI'
  Maybe URI
relativeTo r base =
  case uriScheme base of
    Nothing -> Nothing
    Just bscheme ->
      Just . canonical $
        if isJust (uriScheme r)
          then withPath (uriPath r) r
          else
            withPath
              ( if isPathAbsolute r
                  then uriPath r
                  else
                    if null (uriPath r)
                      then uriPath base
                      else directory (uriPath base) <> uriPath r
              )
              r
                { uriScheme = Just bscheme,
                  uriAuthority = case uriAuthority r of
                    Right auth -> Right auth
                    Left rabs ->
                      case uriAuthority base of
                        Right auth -> Right auth
                        Left babs -> Left (babs || rabs),
                  uriQuery =
                    if not (isPathAbsolute r)
                      && null (uriPath r)
                      && null (uriQuery r)
                      then uriQuery base
                      else uriQuery r
                }
  where
    withPath ps t = t{uriPath = removeDotSegments ps}
    directory ps = take (length ps - 1) ps
    canonical t =
      case uriAuthority t of
        Left True | null (uriPath t) -> t{uriPath = [RText "" ""]}
        Left False | all (T.null . unRText) (uriPath t) -> t{uriPath = []}
        _ -> t

----------------------------------------------------------------------------
-- Helpers

-- | Remove dot segments from a path.
removeDotSegments :: [RText 'PathPiece] -> [RText 'PathPiece]
removeDotSegments = go []
  where
    go out [] = reverse out
    go out (x : xs)
      | unRText x == "." = go (ended xs out) xs
      | unRText x == ".." = go (ended xs (drop 1 out)) xs
      | otherwise = go (x : out) xs
    -- A dot segment at the end leaves a trailing slash.
    ended xs out = if null xs then RText "" "" : out else out
