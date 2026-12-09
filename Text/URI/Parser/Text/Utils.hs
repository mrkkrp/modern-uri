{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      :  Text.URI.Parser.Text.Utils
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Random utilities for our 'Text' parsers.
module Text.URI.Parser.Text.Utils
  ( pHost,
    asciiAlphaChar,
    asciiAlphaNumChar,
    unreservedChar,
    percentEncChar,
    subDelimChar,
    pchar,
    pchar',
  )
where

import Control.Monad
import Data.Char
import Data.List (intercalate)
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as E
import Data.Text (Text)
import qualified Data.Text as T
import Text.Megaparsec
import Text.Megaparsec.Char

-- | Parser that can parse host names.
pHost ::
  MonadParsec e Text m =>
  -- | Demand percent-encoding in reg names
  Bool ->
  m String
pHost pe =
  choice
    [ try (asConsumed ipLiteral),
      regName
    ]
  where
    asConsumed :: MonadParsec e Text m => m a -> m String
    asConsumed p = T.unpack . fst <$> match p
    ipLiteral =
      between (char '[') (char ']') $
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
          (fmap Tokens . NE.nonEmpty . T.unpack $ toks)
          (E.singleton . Label . NE.fromList $ "valid IPv6 address")
    group = do
      x <- takeWhile1P Nothing isHexDigit
      isIPv4 <- option False (True <$ char '.')
      if isIPv4
        then do
          guard (isDecOctet x)
          2 <$ count 2 (octet <* char '.') <* octet
        else 1 <$ guard (T.length x <= 4)
    octet = takeWhile1P Nothing isDigit >>= guard . isDecOctet
    colon = try (char ':' <* notFollowedBy (char ':'))
    ipvFuture = do
      void (char' 'v')
      skipSome hexDigitChar
      void (char '.')
      skipSome (unreservedChar <|> subDelimChar <|> char ':')
    regName = fmap (intercalate ".") . flip sepBy1 (char '.') $ do
      many $
        if pe
          then percentEncChar <|> unreservedChar <|> subDelimChar
          else unreservedCharUnicode <|> subDelimChar
{-# INLINEABLE pHost #-}

-- | Whether the text is a decimal octet of an IPv4 address.
isDecOctet :: Text -> Bool
isDecOctet x =
  T.all isDigit x
    && T.length x <= 3
    && (T.length x == 1 || T.head x /= '0')
    && T.foldl' (\n d -> n * 10 + digitToInt d) 0 x <= (255 :: Int)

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

-- | Parse an ASCII alpha character.
asciiAlphaChar :: MonadParsec e Text m => m Char
asciiAlphaChar = satisfy isAsciiAlpha <?> "ASCII alpha character"
{-# INLINE asciiAlphaChar #-}

-- | Parse an ASCII alpha-numeric character.
asciiAlphaNumChar :: MonadParsec e Text m => m Char
asciiAlphaNumChar = satisfy isAsciiAlphaNum <?> "ASCII alpha-numeric character"
{-# INLINE asciiAlphaNumChar #-}

-- | Parse an unreserved character.
unreservedChar :: MonadParsec e Text m => m Char
unreservedChar = label "unreserved character" . satisfy $ \x ->
  isAsciiAlphaNum x || x == '-' || x == '.' || x == '_' || x == '~'
{-# INLINE unreservedChar #-}

-- | Parse an unreserved character or any character that is not ASCII.
unreservedCharUnicode :: MonadParsec e Text m => m Char
unreservedCharUnicode = label "unreserved character" . satisfy $ \x ->
  not (isAscii x)
    || isAsciiAlphaNum x
    || x == '-'
    || x == '.'
    || x == '_'
    || x == '~'
{-# INLINE unreservedCharUnicode #-}

-- | Parse a percent-encoded character.
percentEncChar :: MonadParsec e Text m => m Char
percentEncChar = do
  void (char '%')
  h <- digitToInt <$> hexDigitChar
  l <- digitToInt <$> hexDigitChar
  return . chr $ h * 16 + l
{-# INLINE percentEncChar #-}

-- | Parse a sub-delimiter character.
subDelimChar :: MonadParsec e Text m => m Char
subDelimChar = oneOf s <?> "sub-delimiter"
  where
    s = E.fromList "!$&'()*+,;="
{-# INLINE subDelimChar #-}

-- | PCHAR thing from the spec.
pchar :: MonadParsec e Text m => m Char
pchar =
  choice
    [ unreservedChar,
      percentEncChar,
      subDelimChar,
      char ':',
      char '@'
    ]
{-# INLINE pchar #-}

-- | 'pchar' adjusted for query parsing.
pchar' :: MonadParsec e Text m => m Char
pchar' =
  choice
    [ unreservedChar,
      percentEncChar,
      char '+' >> pure ' ',
      oneOf s <?> "sub-delimiter",
      char ':',
      char '@'
    ]
  where
    s = E.fromList "!$'()*,;"
{-# INLINE pchar' #-}

isAsciiAlpha :: Char -> Bool
isAsciiAlpha x = isAscii x && isAlpha x

isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum x = isAscii x && isAlphaNum x
