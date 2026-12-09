{-# LANGUAGE LambdaCase #-}

-- |
-- Module      :  Text.URI.Escaping
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- How text is spelled in a URI, an internal module.
module Text.URI.Escaping
  ( percentEncode,
    normalizeSpelling,
    isUnreserved,
    isDelim,
    isDelim',
    isPChar,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char (chr, digitToInt, intToDigit, isAscii, ord, toUpper)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Word (Word8)

-- | Spell text in a URI: write the bytes that satisfy the predicate as they
-- are, a space as a plus sign if asked, and percent-encode the other bytes.
percentEncode ::
  -- | Whether to write a byte as it is
  (Word8 -> Bool) ->
  -- | Whether to write a space as a plus sign
  Bool ->
  -- | The text
  Text ->
  Text
percentEncode literal spaceAsPlus txt =
  if T.all (\c -> isAscii c && literal (fromIntegral (ord c))) txt
    then txt
    else T.unfoldr f (TE.encodeUtf8 txt, [])
  where
    f (bs, c : cs) = Just (c, (bs, cs))
    f (bs, []) =
      case B.uncons bs of
        Nothing -> Nothing
        Just (w, bs')
          | spaceAsPlus && w == 32 -> Just ('+', (bs', []))
          | literal w -> Just (chr (fromIntegral w), (bs', []))
          | otherwise -> Just ('%', (bs', hexDigits w))
{-# INLINE percentEncode #-}

-- | Normalize how text is spelled in a URI as RFC 3986 lets one: decode the
-- percent-encoded unreserved and non-ASCII characters and the given byte,
-- lower the case of the text that is then not percent-encoded if asked,
-- and percent-encode its non-ASCII characters again, writing every
-- percent-encoding in upper case.
normalizeSpelling ::
  -- | Whether to lower the case of the text
  Bool ->
  -- | A byte to decode as well
  Maybe Word8 ->
  -- | The spelling
  ByteString ->
  Text
normalizeSpelling lower decoded bs
  | normal bs = TE.decodeLatin1 bs
  | lower = T.pack (go [] (B.unpack bs))
  | otherwise = T.unfoldr f (bs, [])
  where
    f (b, c : cs) = Just (c, (b, cs))
    f (b, []) =
      case B.uncons b of
        Nothing -> Nothing
        Just (37, b') ->
          let w = byteOf (B.index b' 0) (B.index b' 1)
           in if isUnreserved w || Just w == decoded
                then Just (chr (fromIntegral w), (B.drop 2 b', []))
                else Just ('%', (B.drop 2 b', hexDigits w))
        Just (w, b') -> Just (chr (fromIntegral w), (b', []))
    normal b =
      let (literal, rest) = B.break (== 37) b
       in not (lower && B.any (\w -> w >= 65 && w <= 90) literal)
            && case B.uncons rest of
              Nothing -> True
              Just (_, rest') ->
                let h = B.index rest' 0
                    l = B.index rest' 1
                    w = byteOf h l
                 in isUpperHexDigit h
                      && isUpperHexDigit l
                      && not (isUnreserved w || Just w == decoded)
                      && not (lower && w >= 128)
                      && normal (B.drop 2 rest')
    go plain = \case
      37 : h : l : rest ->
        let w = byteOf h l
         in if isUnreserved w || w >= 128 || Just w == decoded
              then go (w : plain) rest
              else flush plain (encoded w (go [] rest))
      w : rest -> go (w : plain) rest
      [] -> flush plain []
    flush plain rest =
      foldr spell rest (T.unpack (normalize (decode (reverse plain))))
    normalize = if lower then T.toLower else id
    decode = TE.decodeUtf8With TE.lenientDecode . B.pack
    spell c rest
      | isAscii c = c : rest
      | otherwise = B.foldr encoded rest (TE.encodeUtf8 (T.singleton c))

-- | Percent-encode a byte with upper case hexadecimal digits.
encoded :: Word8 -> String -> String
encoded w rest = '%' : hexDigits w ++ rest

-- | The upper case hexadecimal digits of a byte.
hexDigits :: Word8 -> String
hexDigits w = [hexDigit h, hexDigit l]
  where
    (h, l) = fromIntegral w `quotRem` 16
    hexDigit = toUpper . intToDigit

-- | Whether a byte is a decimal digit or an upper case hexadecimal one.
isUpperHexDigit :: Word8 -> Bool
isUpperHexDigit x = (x >= 48 && x <= 57) || (x >= 65 && x <= 70)

-- | The byte that two hexadecimal digits stand for.
byteOf :: Word8 -> Word8 -> Word8
byteOf h l = hexValue h * 16 + hexValue l
  where
    hexValue x = fromIntegral (digitToInt (chr (fromIntegral x)))

isPChar :: (Word8 -> Bool) -> Word8 -> Bool
isPChar f x = isUnreserved x || f x || x == 58 || x == 64
{-# INLINE isPChar #-}

isUnreserved :: Word8 -> Bool
isUnreserved x = isAlphaNum x || other
  where
    other = case x of
      45 -> True
      46 -> True
      95 -> True
      126 -> True
      _ -> False
{-# INLINE isUnreserved #-}

isAlphaNum :: Word8 -> Bool
isAlphaNum x
  | x >= 65 && x <= 90 = True -- 'A'..'Z'
  | x >= 97 && x <= 122 = True -- 'a'..'z'
  | x >= 48 && x <= 57 = True -- '0'..'9'
  | otherwise = False
{-# INLINE isAlphaNum #-}

isDelim :: Word8 -> Bool
isDelim x
  | x == 33 = True
  | x == 36 = True
  | x >= 38 && x <= 44 = True
  | x == 59 = True
  | x == 61 = True
  | otherwise = False
{-# INLINE isDelim #-}

isDelim' :: Word8 -> Bool
isDelim' x
  | x == 33 = True
  | x == 36 = True
  | x >= 39 && x <= 42 = True
  | x == 44 = True
  | x == 59 = True
  | otherwise = False
{-# INLINE isDelim' #-}
