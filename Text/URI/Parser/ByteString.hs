{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      :  Text.URI.Parser.ByteString
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- URI parser for strict 'ByteString', an internal module.
module Text.URI.Parser.ByteString
  ( mkURIBs,
    parserBs,
  )
where

import Control.Monad
import Control.Monad.Catch (MonadThrow (..))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char (ord)
import Data.List (intercalate)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import qualified Data.Set as E
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void
import Data.Word (Word8)
import Text.Megaparsec
import Text.Megaparsec.Byte
import qualified Text.Megaparsec.Byte.Lexer as L

import Text.URI.Types hiding (pHost)

-- | Construct a 'URI' from 'ByteString'. The input you pass to 'mkURIBs'
-- must be a valid URI as per RFC 3986, that is, its components should be
-- percent-encoded where necessary. In case of parse failure
-- 'ParseExceptionBs' is thrown.
--
-- This function uses the 'parserBs' parser under the hood, which you can also
-- use directly in a Megaparsec parser.
--
-- @since 0.3.3.0
mkURIBs :: MonadThrow m => ByteString -> m URI
mkURIBs input =
  case runParser (parserBs <* eof :: Parsec Void ByteString URI) "" input of
    Left b -> throwM (ParseExceptionBs b)
    Right x -> return x

-- | This parser can be used to parse 'URI' from strict 'ByteString'.
-- Remember to use a concrete non-polymorphic parser type for efficiency.
--
-- @since 0.0.2.0
parserBs :: MonadParsec e ByteString m => m URI
parserBs = do
  uriScheme <- optional (try pScheme)
  mauth <- optional pAuthority
  (absPath, uriPath) <-
    pPath (isJust uriScheme) (isJust mauth)
  uriQuery <- option [] pQuery
  uriFragment <- optional pFragment
  let uriAuthority = maybe (Left absPath) Right mauth
  return URI{..}
{-# INLINEABLE parserBs #-}
{-# SPECIALIZE parserBs :: Parsec Void ByteString URI #-}

pScheme :: MonadParsec e ByteString m => m (RText 'Scheme)
pScheme = do
  r <- liftR "scheme" Nothing $ do
    x <- asciiAlphaChar
    xs <- many (asciiAlphaNumChar <|> char 43 <|> char 45 <|> char 46)
    return (x : xs)
  void (char 58)
  return r
{-# INLINE pScheme #-}

pAuthority :: MonadParsec e ByteString m => m Authority
pAuthority = do
  void (string "//")
  authUserInfo <- optional pUserInfo
  authHost <- liftR "host" Nothing pHost
  authPort <- join <$> optional (char 58 *> optional pPort)
  return Authority{..}
{-# INLINE pAuthority #-}

pPort :: MonadParsec e ByteString m => m Word
pPort = do
  s <- getInput
  o <- getOffset
  x <- L.decimal
  if x > toInteger (maxBound :: Word)
    then do
      o' <- getOffset
      setOffset o
      failure
        (Tokens <$> NE.nonEmpty (B.unpack (B.take (o' - o) s)))
        (S.singleton (Label (NE.fromList expecting)))
    else return (fromInteger x)
  where
    expecting = "port number from 0 to " ++ show (maxBound :: Word)
{-# INLINE pPort #-}

-- | Parser that can parse host names.
pHost :: MonadParsec e ByteString m => m [Word8]
pHost =
  choice
    [ try (asConsumed ipLiteral),
      regName
    ]
  where
    asConsumed :: MonadParsec e ByteString m => m a -> m [Word8]
    asConsumed p = B.unpack . fst <$> match p
    ipLiteral =
      between (char 91) (char 93) $
        try ipv6Address <|> ipvFuture
    ipv6Address = do
      o <- getOffset
      (toks, (before, after)) <- match $ do
        before <- sepBy group colon
        after <- optional (string "::" *> sepBy group colon)
        return (before, after)
      unless (validIPv6 before after) $ do
        setOffset o
        failure
          (fmap Tokens . NE.nonEmpty . B.unpack $ toks)
          (E.singleton . Label . NE.fromList $ "valid IPv6 address")
    group = do
      x <- takeWhile1P Nothing isHexDigit
      isIPv4 <- option False (True <$ char 46)
      if isIPv4
        then do
          guard (isDecOctet x)
          2 <$ count 2 (octet <* char 46) <* octet
        else 1 <$ guard (B.length x <= 4)
    octet = takeWhile1P Nothing isDigit >>= guard . isDecOctet
    colon = try (char 58 <* notFollowedBy (char 58))
    ipvFuture = do
      void (char' 118)
      skipSome hexDigitChar
      void (char 46)
      skipSome (unreservedChar <|> subDelimChar <|> char 58)
    regName =
      fmap (intercalate [46]) . flip sepBy1 (char 46) $
        many (percentEncChar <|> unreservedChar <|> subDelimChar)

-- | Whether the bytes are a decimal octet of an IPv4 address.
isDecOctet :: ByteString -> Bool
isDecOctet x =
  B.all isDigit x
    && B.length x <= 3
    && (B.length x == 1 || B.head x /= 48)
    && B.foldl' (\n d -> n * 10 + fromIntegral d - 48) 0 x <= (255 :: Int)

-- | Whether the numbers of 16-bit groups before and after @::@, where an
-- IPv4 address counts as two and may only come last, make an IPv6
-- address.
validIPv6 :: [Int] -> Maybe [Int] -> Bool
validIPv6 before = \case
  Nothing -> sum before == 8 && lastOnly before
  Just after ->
    sum before + sum after <= 7 && all (== 1) before && lastOnly after
  where
    lastOnly = all (== 1) . drop 1 . reverse

pUserInfo :: MonadParsec e ByteString m => m UserInfo
pUserInfo = do
  -- Commit to user info only once an @ follows it, so that its errors are
  -- reported.
  void . label "username" . try . lookAhead $
    takeWhileP Nothing isUserInfoChar *> char 64
  uiUsername <-
    liftR
      "username"
      Nothing
      ( label "username" $
          many (unreservedChar <|> percentEncChar <|> subDelimChar)
      )
  uiPassword <- optional $ do
    void (char 58)
    liftR
      "password"
      Nothing
      (many (unreservedChar <|> percentEncChar <|> subDelimChar <|> char 58))
  void (char 64)
  return UserInfo{..}
{-# INLINE pUserInfo #-}

pPath ::
  MonadParsec e ByteString m =>
  Bool ->
  Bool ->
  m (Bool, [RText 'PathPiece])
pPath hasScheme hasAuth = do
  doubleSlash <- lookAhead (option False (True <$ string "//"))
  when (doubleSlash && not hasAuth) $
    (unexpected . Tokens . NE.fromList) [47, 47]
  absPath <- option False (True <$ char 47)
  -- A colon in the first segment of a relative-path reference would make
  -- it a scheme.
  let relative = not (hasScheme || hasAuth || absPath)
  when relative . void . lookAhead $
    takeWhileP Nothing isSegmentNcChar *> notFollowedBy (char 58)
  -- After an authority, the path is either empty or begins with a slash.
  pieces <-
    if hasAuth && not absPath
      then return []
      else
        (:)
          <$> pPathPiece (if relative then Just 58 else Nothing)
          <*> many (char 47 *> pPathPiece Nothing)
  -- The empty relative path has no segments, rather than an empty one.
  return
    ( absPath,
      if absPath || not (all (T.null . unRText) pieces) then pieces else []
    )
{-# INLINE pPath #-}

pPathPiece ::
  MonadParsec e ByteString m =>
  Maybe Word8 ->
  m (RText 'PathPiece)
pPathPiece encodedHere =
  liftR
    "path piece"
    encodedHere
    (label "path piece" (many pchar))

pQuery :: MonadParsec e ByteString m => m [QueryParam]
pQuery = do
  void (char 63)
  flip sepBy1 (char 38) . label "query parameter" $ do
    k <- liftR "query key" Nothing (many queryChar)
    mv <-
      optional
        (char 61 *> liftR "query value" Nothing value)
    return (maybe (QueryFlag k) (QueryParam k) mv)
  where
    value = many (queryChar <|> char 61)
    queryChar = pchar' <|> char 47 <|> char 63
{-# INLINE pQuery #-}

pFragment :: MonadParsec e ByteString m => m (RText 'Fragment)
pFragment = do
  void (char 35)
  liftR
    "fragment"
    Nothing
    ( many . label "fragment character" $
        pchar <|> char 47 <|> char 63
    )
{-# INLINE pFragment #-}

----------------------------------------------------------------------------
-- Helpers

-- | Lift text that a parser consumes into @'RText' l@.
liftR ::
  (MonadParsec e ByteString m, RLabel l) =>
  -- | What is being parsed
  String ->
  -- | A byte that the renders percent-encode in this place
  Maybe Word8 ->
  -- | How to parse @['Word8']@ that will be converted to 'Text'
  m [Word8] ->
  m (RText l)
liftR lbl encodedHere p = do
  o <- getOffset
  (toks, s) <- match p
  o' <- getOffset
  let bytes = B.pack s
  case TE.decodeUtf8' bytes of
    Left _ -> do
      let unexp = NE.fromList (B.unpack toks)
          expecting = NE.fromList (lbl ++ " that can be decoded as UTF-8")
      parseError
        ( TrivialError
            o
            (Just (Tokens unexp))
            (S.singleton (Label expecting))
        )
    Right text ->
      -- Unless a byte is percent-encoded, each one is a token.
      let spelling =
            if o' - o == B.length bytes then Nothing else Just (toks)
       in maybe empty return (parsedRText encodedHere spelling text)
{-# INLINE liftR #-}

asciiAlphaChar :: MonadParsec e ByteString m => m Word8
asciiAlphaChar = satisfy isAsciiAlpha <?> "ASCII alpha character"
{-# INLINE asciiAlphaChar #-}

asciiAlphaNumChar :: MonadParsec e ByteString m => m Word8
asciiAlphaNumChar = satisfy isAsciiAlphaNum <?> "ASCII alpha-numeric character"
{-# INLINE asciiAlphaNumChar #-}

unreservedChar :: MonadParsec e ByteString m => m Word8
unreservedChar = label "unreserved character" . satisfy $ \x ->
  isAsciiAlphaNum x || x == 45 || x == 46 || x == 95 || x == 126
{-# INLINE unreservedChar #-}

percentEncChar :: MonadParsec e ByteString m => m Word8
percentEncChar = do
  void (char 37)
  h <- restoreDigit <$> hexDigitChar
  l <- restoreDigit <$> hexDigitChar
  return (h * 16 + l)
{-# INLINE percentEncChar #-}

subDelimChar :: MonadParsec e ByteString m => m Word8
subDelimChar = oneOf s <?> "sub-delimiter"
  where
    s = E.fromList (fromIntegral . ord <$> "!$&'()*+,;=")
{-# INLINE subDelimChar #-}

pchar :: MonadParsec e ByteString m => m Word8
pchar =
  choice
    [ unreservedChar,
      percentEncChar,
      subDelimChar,
      char 58,
      char 64
    ]
{-# INLINE pchar #-}

pchar' :: MonadParsec e ByteString m => m Word8
pchar' =
  choice
    [ unreservedChar,
      percentEncChar,
      char 43 >> pure 32,
      oneOf s <?> "sub-delimiter",
      char 58,
      char 64
    ]
  where
    s = E.fromList (fromIntegral . ord <$> "!$'()*,;")
{-# INLINE pchar' #-}

-- | Whether a byte can occur in the first segment of a relative-path
-- reference, taking a percent sign for the start of a percent-encoded byte.
isSegmentNcChar :: Word8 -> Bool
isSegmentNcChar x = isAsciiAlphaNum x || B.elem x "-._~!$&'()*+,;=@%"

-- | Whether a byte can occur in user info, taking a percent sign for the
-- start of a percent-encoded byte.
isUserInfoChar :: Word8 -> Bool
isUserInfoChar x = isAsciiAlphaNum x || B.elem x "-._~!$&'()*+,;=:%"

isAsciiAlpha :: Word8 -> Bool
isAsciiAlpha x
  | 65 <= x && x <= 90 = True
  | 97 <= x && x <= 122 = True
  | otherwise = False

isAsciiAlphaNum :: Word8 -> Bool
isAsciiAlphaNum x
  | isAsciiAlpha x = True
  | isDigit x = True
  | otherwise = False

isDigit :: Word8 -> Bool
isDigit x = 48 <= x && x <= 57

isHexDigit :: Word8 -> Bool
isHexDigit x
  | isDigit x = True
  | 65 <= x && x <= 70 = True
  | 97 <= x && x <= 102 = True
  | otherwise = False

restoreDigit :: Word8 -> Word8
restoreDigit x
  | 48 <= x && x <= 57 = x - 48
  | 65 <= x && x <= 70 = x - 55
  | 97 <= x && x <= 102 = x - 87
  | otherwise = error "Text.URI.Parser.restoreDigit: bad input"
