{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      :  Text.URI.Types
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- 'URI' types, an internal module.
module Text.URI.Types
  ( -- * Data types
    URI (..),
    makeAbsolute,
    encodedPath,
    isPathAbsolute,
    Authority (..),
    UserInfo (..),
    QueryParam (..),
    ParseException (..),
    ParseExceptionBs (..),

    -- * Refined text
    RText (..),
    RTextLabel (..),
    RLabel,
    mkScheme,
    mkHost,
    mkUsername,
    mkPassword,
    mkPathPiece,
    mkQueryKey,
    mkQueryValue,
    mkFragment,
    parsedRText,
    unRText,
    rtextSpelling,
    RTextException (..),

    -- * Utils
    pHost,
  )
where

import Control.DeepSeq
import Control.Monad
import Control.Monad.Catch (Exception (..), MonadThrow (..))
import Data.ByteString (ByteString)
import Data.Char
import Data.Data (Data)
import Data.Either (fromLeft)
import Data.Hashable (Hashable)
import Data.List (intercalate)
import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Typeable (Typeable, cast)
import Data.Void
import Data.Word (Word16, Word8)
import GHC.Generics
import qualified Language.Haskell.TH.Syntax as TH
import Numeric (showHex, showInt)
import Test.QuickCheck
import Text.Megaparsec

import Text.URI.Escaping
import Text.URI.Parser.Text.Utils (pHost)

----------------------------------------------------------------------------
-- Data types

-- | Uniform resource identifier (URI) reference. We use refined 'Text'
-- (@'RText' l@) here because information is presented in human-readable
-- form, i.e. percent-decoded, and thus it may contain Unicode characters.
data URI = URI
  { -- | URI scheme, if 'Nothing', then the URI reference is relative
    uriScheme :: Maybe (RText 'Scheme),
    -- | 'Authority' component in 'Right' or a 'Bool' value in 'Left'
    -- indicating if 'uriPath' path is absolute ('True') or relative
    -- ('False'); if we have an 'Authority' component, then the path is
    -- necessarily absolute, see 'isPathAbsolute'
    --
    -- __Note__: before version /0.1.0.0/ type of 'uriAuthority' was
    -- @'Maybe' 'Authority'@
    uriAuthority :: Either Bool Authority,
    -- | Segments of the path, which may be empty; each segment of an
    -- absolute path follows a slash, so @\/@ is @[\"\"]@ and a trailing
    -- slash is a final empty segment, while the segments of a relative
    -- path are separated by slashes
    --
    -- __Note__: from version /0.2.0.0/ until /1.0.0.0/ type of 'uriPath'
    -- was @Maybe (Bool, NonEmpty (RText 'PathPiece'))@, which had no empty
    -- segments and held whether the path had a trailing slash in the 'Bool'
    uriPath :: [RText 'PathPiece],
    -- | Query parameters, RFC 3986 does not define the inner organization
    -- of the query string, so we deconstruct it following RFC 1866 here;
    -- every part between ampersands is a parameter, so the empty query
    -- @?@ is a single flag with an empty key, while '[]' is no query
    uriQuery :: [QueryParam],
    -- | Fragment, without @#@
    uriFragment :: Maybe (RText 'Fragment)
  }
  deriving (Show, Eq, Ord, Data, Generic)

-- | @since 0.3.5.0
instance Hashable URI

instance Arbitrary URI where
  arbitrary = do
    uriScheme <- arbitrary
    uriAuthority <- arbitrary
    pieces <- arbitrary
    -- Without an authority, a path cannot begin with an empty segment that
    -- other segments follow, and the absolute path / is a single one.
    let uriPath = case uriAuthority of
          Right _ -> pieces
          Left absolute ->
            case dropWhile (T.null . unRText) pieces of
              [] -> [RText "" "" | absolute]
              ps -> ps
    uriQuery <- arbitrary
    uriFragment <- arbitrary
    return URI{..}

instance NFData URI

-- | @since 0.3.1.0
instance TH.Lift URI where
  lift = liftData
  liftTyped = TH.Code . TH.unsafeTExpCoerce . TH.lift

-- | Make a given 'URI' reference absolute using the supplied @'RText'
-- 'Scheme'@ if necessary.
makeAbsolute :: RText 'Scheme -> URI -> URI
makeAbsolute scheme uri =
  case uriScheme uri of
    Just _ -> uri
    Nothing ->
      let path = encodedPath uri
       in path `seq` uri{uriScheme = Just scheme, uriPath = path}

-- | The path of a 'URI' as it is spelled: if the 'URI' is a relative-path
-- reference, the colons of its first segment, which would make a scheme,
-- are percent-encoded.
encodedPath :: URI -> [RText 'PathPiece]
encodedPath uri =
  case (uriScheme uri, uriAuthority uri, uriPath uri) of
    (Nothing, Left False, RText txt spelling : ps)
      | T.elem ':' spelling -> RText txt (T.replace ":" "%3A" spelling) : ps
    (_, _, ps) -> ps
{-# INLINE encodedPath #-}

-- | Return 'True' if the path in a given 'URI' is absolute.
--
-- @since 0.1.0.0
isPathAbsolute :: URI -> Bool
isPathAbsolute = fromLeft True . uriAuthority

-- | Authority component of 'URI'.
data Authority = Authority
  { -- | User information
    authUserInfo :: Maybe UserInfo,
    -- | Host
    authHost :: RText 'Host,
    -- | Port number, 'Nothing' also for an empty port, which RFC 3986
    -- recommends to leave out
    authPort :: Maybe Word
  }
  deriving (Show, Eq, Ord, Data, Generic)

-- | @since 0.3.5.0
instance Hashable Authority

instance Arbitrary Authority where
  arbitrary =
    Authority
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary

instance NFData Authority

-- | @since 0.3.1.0
instance TH.Lift Authority where
  lift = liftData
  liftTyped = TH.Code . TH.unsafeTExpCoerce . TH.lift

-- | User info as a combination of username and password.
data UserInfo = UserInfo
  { -- | Username
    uiUsername :: RText 'Username,
    -- | Password, 'Nothing' means that there was no @:@ character in the
    -- user info string
    uiPassword :: Maybe (RText 'Password)
  }
  deriving (Show, Eq, Ord, Data, Generic)

-- | @since 0.3.5.0
instance Hashable UserInfo

instance Arbitrary UserInfo where
  arbitrary =
    UserInfo
      <$> arbitrary
      <*> arbitrary

instance NFData UserInfo

-- | @since 0.3.1.0
instance TH.Lift UserInfo where
  lift = liftData
  liftTyped = TH.Code . TH.unsafeTExpCoerce . TH.lift

-- | Query parameter either in the form of flag or as a pair of key and
-- value. Both a key and a value can be empty.
data QueryParam
  = -- | Flag parameter
    QueryFlag (RText 'QueryKey)
  | -- | Key–value pair
    QueryParam (RText 'QueryKey) (RText 'QueryValue)
  deriving (Show, Eq, Ord, Data, Generic)

-- | @since 0.3.5.0
instance Hashable QueryParam

instance Arbitrary QueryParam where
  arbitrary =
    oneof
      [ QueryFlag <$> arbitrary,
        QueryParam <$> arbitrary <*> arbitrary
      ]

instance NFData QueryParam

-- | @since 0.3.1.0
instance TH.Lift QueryParam where
  lift = liftData
  liftTyped = TH.Code . TH.unsafeTExpCoerce . TH.lift

-- | Parse exception thrown by 'mkURI' when a given 'Text' value cannot be
-- parsed as a 'URI'.
newtype ParseException
  = -- | Arguments are: original input and parse error
    ParseException (ParseErrorBundle Text Void)
  deriving (Show, Eq, Data, Generic)

instance Exception ParseException where
  displayException (ParseException b) = errorBundlePretty b

instance NFData ParseException

-- | Parse exception thrown by 'mkURIBs' when a given 'ByteString' value cannot be
-- parsed as a 'URI'.
--
-- @since 0.3.3.0
newtype ParseExceptionBs
  = -- | Arguments are: original input and parse error
    ParseExceptionBs (ParseErrorBundle ByteString Void)
  deriving (Show, Eq, Data, Generic)

instance Exception ParseExceptionBs where
  displayException (ParseExceptionBs b) = errorBundlePretty b

instance NFData ParseExceptionBs

----------------------------------------------------------------------------
-- Refined text

-- | Refined text labelled at the type level, along with how it is spelled
-- in a URI: percent-encoded where needed and normalized as RFC 3986 lets
-- one, which in most cases is the text itself.
--
-- The smart constructors choose the spelling, while the parsers keep the
-- one of their input, since RFC 3986 does not let a reserved character
-- stand for its percent-encoding.
data RText (l :: RTextLabel) = RText !Text !Text
  deriving (Eq, Ord, Data, Generic)

-- | @since 0.3.5.0
instance Hashable (RText l)

instance Show (RText l) where
  showsPrec d (RText txt spelling)
    | txt == spelling = showsPrec d txt
    | otherwise =
        showParen (d > 10) $
          showsPrec 11 txt . showString " spelled " . showsPrec 11 spelling

instance NFData (RText l)

-- | @since 0.3.1.0
instance Typeable l => TH.Lift (RText l) where
  lift = liftData
  liftTyped = TH.Code . TH.unsafeTExpCoerce . TH.lift

-- | Refined text labels.
data RTextLabel
  = -- | See 'mkScheme'
    Scheme
  | -- | See 'mkHost'
    Host
  | -- | See 'mkUsername'
    Username
  | -- | See 'mkPassword'
    Password
  | -- | See 'mkPathPiece'
    PathPiece
  | -- | See 'mkQueryKey'
    QueryKey
  | -- | See 'mkQueryValue'
    QueryValue
  | -- | See 'mkFragment'
    Fragment
  deriving (Show, Eq, Ord, Data, Generic)

-- | This type class associates checking, normalization, spelling, and a
-- term level label with a label on the type level.
--
-- We would like to have a closed type class here, and so we achieve almost
-- that by not exporting 'RLabel' and 'mkRText' (only specialized helpers
-- like 'mkScheme').
class RLabel (l :: RTextLabel) where
  -- | Whether the text is a valid value with the label.
  rcheck :: Text -> Bool

  -- | Whether the text is normalized to lower case.
  rlowerCase :: Bool
  rlowerCase = False

  -- | Whether the smart constructors write a byte as it is rather than
  -- percent-encode it.
  rliteral :: Word8 -> Bool

  -- | Whether a space is written as a plus sign.
  rspaceAsPlus :: Bool
  rspaceAsPlus = False

  -- | The label at the term level, which 'RTextException' reports.
  rlabel :: RTextLabel

-- | Construct a refined text value.
mkRText :: forall m l. (MonadThrow m, RLabel l) => Text -> m (RText l)
mkRText txt =
  if rcheck @l txt
    then return (refine txt)
    else throwM (RTextException (rlabel @l) txt)

-- | Construct a refined text value without checking the text, which every
-- text passes for some labels.
refine :: forall l. RLabel l => Text -> RText l
refine txt =
  RText txt' (percentEncode (rliteral @l) (rspaceAsPlus @l) txt')
  where
    txt' = if rlowerCase @l then T.toLower txt else txt

-- | Construct a refined text value from text that a parser read, keeping
-- its spelling.
parsedRText ::
  forall l.
  RLabel l =>
  -- | A byte that the renders percent-encode in this place
  Maybe Word8 ->
  -- | The spelling, if it has percent-encoded bytes
  Maybe ByteString ->
  -- | The text
  Text ->
  Maybe (RText l)
parsedRText encodedHere mspelling txt =
  if rcheck @l txt
    then Just $! RText txt' spelling
    else Nothing
  where
    txt' = if rlowerCase @l then T.toLower txt else txt
    spelling = case mspelling of
      Nothing ->
        if rspaceAsPlus @l && T.elem ' ' txt'
          then T.map (\x -> if x == ' ' then '+' else x) txt'
          else txt'
      Just s -> normalizeSpelling (rlowerCase @l) encodedHere s
{-# INLINE parsedRText #-}

-- | Lift a 'Text' value into @'RText' 'Scheme'@.
--
-- Scheme names consist of a sequence of characters beginning with a letter
-- and followed by any combination of letters, digits, plus @\"+\"@, period
-- @\".\"@, or hyphen @\"-\"@.
--
-- This smart constructor performs normalization of valid schemes by
-- converting them to lower case.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.1>
mkScheme :: MonadThrow m => Text -> m (RText 'Scheme)
mkScheme = mkRText

instance RLabel 'Scheme where
  rcheck = ifMatches $ do
    void . satisfy $ \x ->
      isAscii x && isAlpha x
    skipMany . satisfy $ \x ->
      isAscii x && isAlphaNum x || x == '+' || x == '-' || x == '.'
  rlowerCase = True
  rliteral x = isUnreserved x || x == 43
  rlabel = Scheme

instance Arbitrary (RText 'Scheme) where
  arbitrary = arbScheme

-- | Lift a 'Text' value into @'RText' 'Host'@.
--
-- The host sub-component of authority is identified by an IP literal
-- encapsulated within square brackets, an IPv4 address in dotted-decimal
-- form, or a registered name.
--
-- A registered name may hold unreserved characters, sub-delimiters, and any
-- character that is not ASCII, but no other ASCII character, since RFC 3986
-- does not let URI producers percent-encode ASCII characters in a host. A
-- host that begins with @[@ is an IP literal.
--
-- This smart constructor performs normalization of valid hosts by
-- converting them to lower case.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.2.2>
mkHost :: MonadThrow m => Text -> m (RText 'Host)
mkHost = mkRText

instance RLabel 'Host where
  rcheck = (ifMatches . void . pHost) False
  rlowerCase = True
  -- Only IP literals have colons and square brackets.
  rliteral x = isUnreserved x || isDelim x || x `elem` [58, 91, 93]
  rlabel = Host

instance Arbitrary (RText 'Host) where
  arbitrary = arbHost

-- | Lift a 'Text' value into @'RText' 'Username'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.2.1>
mkUsername :: Text -> RText 'Username
mkUsername = refine

instance RLabel 'Username where
  rcheck = const True
  rliteral x = isUnreserved x || isDelim x
  rlabel = Username

instance Arbitrary (RText 'Username) where
  arbitrary = arbText mkUsername

-- | Lift a 'Text' value into @'RText' 'Password'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.2.1>
mkPassword :: Text -> RText 'Password
mkPassword = refine

instance RLabel 'Password where
  rcheck = const True
  rliteral x = isUnreserved x || isDelim x || x == 58
  rlabel = Password

instance Arbitrary (RText 'Password) where
  arbitrary = arbText mkPassword

-- | Lift a 'Text' value into @'RText' 'PathPiece'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.3>
mkPathPiece :: Text -> RText 'PathPiece
mkPathPiece = refine

instance RLabel 'PathPiece where
  rcheck = const True
  rliteral x = isUnreserved x || x == 58 || x == 64
  rlabel = PathPiece

instance Arbitrary (RText 'PathPiece) where
  arbitrary = arbText mkPathPiece

-- | Lift a 'Text' value into @'RText' 'QueryKey'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.4>
mkQueryKey :: Text -> RText 'QueryKey
mkQueryKey = refine

instance RLabel 'QueryKey where
  rcheck = const True
  rliteral x = isPChar isDelim' x || x == 47 || x == 63
  rspaceAsPlus = True
  rlabel = QueryKey

instance Arbitrary (RText 'QueryKey) where
  arbitrary = arbText mkQueryKey

-- | Lift a 'Text' value into @'RText' 'QueryValue'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.4>
mkQueryValue :: Text -> RText 'QueryValue
mkQueryValue = refine

instance RLabel 'QueryValue where
  rcheck = const True
  rliteral x = isPChar isDelim' x || x == 47 || x == 63
  rspaceAsPlus = True
  rlabel = QueryValue

instance Arbitrary (RText 'QueryValue) where
  arbitrary = arbText mkQueryValue

-- | Lift a 'Text' value into @'RText' 'Fragment'@.
--
-- This smart constructor does not perform any sort of normalization.
--
-- __Note__: before version /1.0.0.0/ this smart constructor returned its
-- result in a 'MonadThrow' monad.
--
-- See also: <https://tools.ietf.org/html/rfc3986#section-3.5>
mkFragment :: Text -> RText 'Fragment
mkFragment = refine

instance RLabel 'Fragment where
  rcheck = const True
  rliteral x = isPChar isDelim x || x == 47 || x == 63
  rlabel = Fragment

instance Arbitrary (RText 'Fragment) where
  arbitrary = arbText mkFragment

-- | Project a plain strict 'Text' value from a refined @'RText' l@ value.
unRText :: RText l -> Text
unRText (RText txt _) = txt

-- | Project how a refined @'RText' l@ value is spelled in a URI: its text,
-- percent-encoded where needed and normalized as RFC 3986 allows.
--
-- The renders write this spelling, save for the colons in the first segment
-- of a relative-path reference, which they percent-encode since a colon
-- there would make a scheme.
--
-- @since 1.0.0.0
rtextSpelling :: RText l -> Text
rtextSpelling (RText _ spelling) = spelling

-- | The exception is thrown when a refined @'RText' l@ value cannot be
-- constructed because the given 'Text' value is not correct.
data RTextException
  = -- | 'RTextLabel' identifying what sort of refined text value could not be
    -- constructed and the input that was supplied, as a 'Text' value
    RTextException RTextLabel Text
  deriving (Show, Eq, Ord, Data, Generic)

instance Exception RTextException where
  displayException (RTextException lbl txt) =
    "The value \""
      ++ T.unpack txt
      ++ "\" could not be lifted into a "
      ++ show lbl

----------------------------------------------------------------------------
-- Parser helpers

-- | Return 'True' if the given parser can consume 'Text' in its entirety.
ifMatches :: Parsec Void Text () -> Text -> Bool
ifMatches p = isJust . parseMaybe p

----------------------------------------------------------------------------
-- Arbitrary helpers

-- | Generator of 'Arbitrary' schemes.
arbScheme :: Gen (RText 'Scheme)
arbScheme = do
  let g = oneof [choose ('a', 'z'), choose ('A', 'Z')]
  x <- g
  xs <-
    listOf $
      frequency [(3, g), (1, choose ('0', '9')), (1, elements "+-.")]
  return . fromJust . mkScheme . T.pack $ x : xs

-- | Generator of 'Arbitrary' hosts.
arbHost :: Gen (RText 'Host)
arbHost =
  fromJust . mkHost . T.pack
    <$> frequency
      [ (1, ipLiteral),
        (2, ipv4Address),
        (4, regName),
        (1, return "")
      ]
  where
    ipLiteral = do
      xs <- oneof [ipv6Address, ipvFuture]
      return ("[" ++ xs ++ "]")
    ipv6Address = do
      ipv4Tail <- arbitrary
      let n = if ipv4Tail then 6 else 8
      groups <- fmap (`showHex` "") <$> vectorOf n (arbitrary :: Gen Word16)
      end <- if ipv4Tail then pure <$> ipv4Address else return []
      oneof
        [ return (intercalate ":" (groups ++ end)),
          do
            i <- choose (0, n - 1)
            k <- choose (1, n - i)
            let before = take i groups
                after = drop (i + k) groups ++ end
            return (intercalate ":" before ++ "::" ++ intercalate ":" after)
        ]
    ipv4Address =
      intercalate "." . fmap (`showInt` "")
        <$> vectorOf 4 (arbitrary :: Gen Word8)
    ipvFuture = do
      v <- listOf1 (oneof [choose ('0', '9'), choose ('a', 'f')])
      xs <-
        listOf1 $
          frequency
            [ (3, choose ('a', 'z')),
              (3, choose ('A', 'Z')),
              (2, choose ('0', '9')),
              (2, elements "-._~!$&'()*+,;=:")
            ]
      return ("v" ++ v ++ "." ++ xs)
    domainLabel = do
      let g =
            arbitrary `suchThat` \x -> isUnreservedChar x || not (isAscii x)
      x <- g
      xs <-
        listOf $
          frequency [(6, g), (2, return '-'), (1, elements "!$&'()*+,;=")]
      x' <- g
      return ([x] ++ xs ++ [x'])
    regName = intercalate "." <$> resize 5 (listOf1 domainLabel)

-- | Return 'True' if the given character is unreserved.
isUnreservedChar :: Char -> Bool
isUnreservedChar x =
  isAlphaNum x || x == '-' || x == '.' || x == '_' || x == '~'

-- | Make generator for refined text given how to lift a possibly empty
-- arbitrary 'Text' value into a refined type.
arbText :: (Text -> RText l) -> Gen (RText l)
arbText f = f . T.pack <$> listOf arbitrary

----------------------------------------------------------------------------
-- TH lifting helpers

liftData :: (Data a, TH.Quote m) => a -> m TH.Exp
liftData = TH.dataToExpQ (fmap liftText . cast)

liftText :: TH.Quote m => Text -> m TH.Exp
liftText t = TH.AppE (TH.VarE 'T.pack) <$> TH.lift (T.unpack t)
