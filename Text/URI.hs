{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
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
    appendPath,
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
    rtextSpelling,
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

import Control.Applicative ((<|>))
import Data.Either (isRight)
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
-- 'mkScheme' and 'mkHost' reject an invalid 'Data.Text.Text' value by
-- throwing the 'RTextException'. Remember that the 'Maybe' datatype is
-- also an instance of 'Control.Monad.Catch.MonadThrow', and so one could
-- as well use them in the 'Maybe' monad. The other smart constructors
-- accept any 'Data.Text.Text' value.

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
-- This function returns 'Nothing' exactly when the base 'URI' is not
-- absolute itself, that is, when it has no scheme.
--
-- > base <- mkURI "http://a/b/c/d;p?q"
-- > reference <- mkURI "../g"
-- > render <$> relativeTo reference base -- Just "http://a/b/g"
--
-- These are more references resolved against the same base, the one that
-- the examples of section 5.4 of RFC 3986 use:
--
-- > "g"          -> "http://a/b/c/g"
-- > "g/"         -> "http://a/b/c/g/"
-- > "./g"        -> "http://a/b/c/g"
-- > "/g"         -> "http://a/g"
-- > "//g"        -> "http://g"
-- > "g:h"        -> "g:h"
-- > "?y"         -> "http://a/b/c/d;p?y"
-- > "#s"         -> "http://a/b/c/d;p?q#s"
-- > "g?y#s"      -> "http://a/b/c/g?y#s"
-- > ""           -> "http://a/b/c/d;p?q"
-- > "."          -> "http://a/b/c/"
-- > ".."         -> "http://a/b/"
-- > "../.."      -> "http://a/"
-- > "../../../g" -> "http://a/g"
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
      Just $
        if isJust (uriScheme r) || isRight (uriAuthority r)
          then
            withPath
              (isPathAbsolute r)
              (uriPath r)
              r{uriScheme = uriScheme r <|> Just bscheme}
          else
            if hasEmptyPath
              then
                r
                  { uriScheme = Just bscheme,
                    uriAuthority = uriAuthority base,
                    uriPath = uriPath base,
                    uriQuery =
                      if null (uriQuery r)
                        then uriQuery base
                        else uriQuery r
                  }
              else
                let t =
                      r
                        { uriScheme = Just bscheme,
                          uriAuthority = uriAuthority base
                        }
                 in if isPathAbsolute r || hasRootOnly
                      then withPath True (encodedPath r) t
                      else
                        withPath
                          (isPathAbsolute base)
                          (directory (uriPath base) <> encodedPath r)
                          t
  where
    hasEmptyPath =
      case (uriAuthority r, uriPath r) of
        (Left False, []) -> True
        (Left False, [x]) -> T.null (unRText x)
        _ -> False
    -- The path of a reference is merged with the empty path after an
    -- authority as with the path @/@.
    hasRootOnly = isRight (uriAuthority base) && null (uriPath base)
    directory ps = take (length ps - 1) ps
    withPath absolute ps t =
      case (uriAuthority t, removeDotSegments absolute ps) of
        (Left _, (absolute', ps')) ->
          t{uriAuthority = Left absolute', uriPath = ps'}
        (_, (_, ps')) -> t{uriPath = ps'}

-- | @'appendPath' pieces uri@ appends path segments to the path of @uri@,
-- taking all of it for a directory, unlike 'relativeTo', which replaces its
-- last segment.
--
-- A trailing slash, which is an empty last segment, does not stay before
-- the appended segments, and the query and the fragment stay as they are.
--
-- > base <- mkURI "https://example.org/pub?q=1"
-- > render (appendPath (mkPathPiece <$> ["some", "subdir"]) base)
-- > -- "https://example.org/pub/some/subdir?q=1"
--
-- @since 1.0.0.0
appendPath :: [RText 'PathPiece] -> URI -> URI
appendPath [] uri = uri
appendPath pieces uri = uri{uriPath = directory (uriPath uri) <> pieces}
  where
    directory ps =
      case reverse ps of
        x : xs | T.null (unRText x) -> reverse xs
        _ -> ps

----------------------------------------------------------------------------
-- Helpers

-- | Remove dot segments from a path, absolute or not, as section 5.2.4 of
-- RFC 3986 says, which makes a relative path absolute when a @..@ segment
-- removes its first segment.
removeDotSegments ::
  Bool ->
  [RText 'PathPiece] ->
  (Bool, [RText 'PathPiece])
removeDotSegments = \case
  True -> go True []
  False -> \case
    x : ps@(_ : _) | isDot x -> removeDotSegments False ps
    x : ps
      | T.null (unRText x) -> if null ps then (False, []) else go True [] ps
    [x] | isDot x -> (False, [])
    x : ps -> go False [x] ps
    [] -> (False, [])
  where
    go absolute !out = \case
      [] -> let !ps = reverse out in (absolute, ps)
      x : ps
        | unRText x == "." -> go absolute (ended ps out) ps
        | unRText x == ".." ->
            case out of
              [_] | not absolute -> go True (ended ps []) ps
              _ -> go absolute (ended ps (drop 1 out)) ps
        | otherwise -> go absolute (x : out) ps
    isDot x = unRText x == "." || unRText x == ".."
    -- A dot segment at the end leaves a trailing slash.
    ended ps out = if null ps then RText "" "" : out else out
