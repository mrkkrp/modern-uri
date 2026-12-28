{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Text.URISpec (spec) where

import Control.Exception (SomeException, displayException, throwIO)
import Control.Monad
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B8
import Data.Char
  ( chr,
    digitToInt,
    isAlpha,
    isAlphaNum,
    isAscii,
    isDigit,
    isHexDigit,
    toLower,
    toUpper,
  )
import Data.Either (isLeft, isRight)
import Data.Hashable (hash)
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Void
import Test.Hspec
import Test.Hspec.Megaparsec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck
import Text.Megaparsec
import Text.ParserCombinators.ReadP qualified as R

import Text.URI (RTextException (..), RTextLabel (..), URI (..))
import Text.URI qualified as URI

instance Arbitrary Text where
  arbitrary = T.pack <$> arbitrary

spec :: Spec
spec = do
  describe "mkURI" $ do
    parsing URI.mkURI
    it "accepts valid URIs" $ do
      uri <- mkTestURI
      URI.mkURI testURI `shouldReturn` uri
    it "accepts a URI with an underscore in host name" $ do
      scheme <- URI.mkScheme "http"
      host <- URI.mkHost "auth_service"
      let path = URI.mkPathPiece <$> ["api", "v1", "users", "validate"]
      URI.mkURI "http://auth_service:3000/api/v1/users/validate"
        `shouldReturn` URI
          { uriScheme = Just scheme,
            uriAuthority =
              Right
                URI.Authority
                  { URI.authUserInfo = Nothing,
                    URI.authHost = host,
                    URI.authPort = Just 3000
                  },
            uriPath = path,
            uriQuery = [],
            uriFragment = Nothing
          }
    it "rejects invalid URIs" $ do
      let e =
            err 0 . mconcat $
              [ utok 'ч',
                etok '#',
                etok '/',
                etoks "//",
                etok '?',
                elabel "ASCII alpha character",
                elabel "path piece",
                eeof
              ]
          b =
            ParseErrorBundle
              { bundleErrors = e :| [],
                bundlePosState = initialPosState s
              }
          s = "что-то"
      URI.mkURI s `shouldThrow` (== URI.ParseException b)
  describe "mkURIBs" $ do
    parsing (URI.mkURIBs . TE.encodeUtf8)
    it "accepts valid URIs" $ do
      uri <- mkTestURI
      URI.mkURIBs testURI `shouldReturn` uri
    it "rejects invalid URIs" $ do
      let e =
            err 0 . mconcat $
              [ utok 0xd1,
                etok 35,
                etok 47,
                etoks "//",
                etok 63,
                elabel "ASCII alpha character",
                elabel "path piece",
                eeof
              ]
          b =
            ParseErrorBundle
              { bundleErrors = e :| [],
                bundlePosState = initialPosState s
              }
          s = TE.encodeUtf8 "что-то"
      URI.mkURIBs s `shouldThrow` (== URI.ParseExceptionBs b)
  describe "parser and parserBs" $
    modifyMaxSuccess (const 10000) $ do
      it "agree on what looks like a URI reference" $
        forAll uriLike $ \s ->
          (URI.mkURI s :: Maybe URI) `shouldBe` URI.mkURIBs (TE.encodeUtf8 s)
      it "accept what RFC 3986 calls a URI reference" $
        forAll (uriLike `suchThat` representable) $ \s -> do
          let accepted = isRight :: Either SomeException URI -> Bool
          accepted (URI.mkURI s) `shouldBe` isURIReference (T.unpack s)
          accepted (URI.mkURIBs (TE.encodeUtf8 s))
            `shouldBe` isURIReference (T.unpack s)
      it "report the same errors on ASCII input" $
        forAll (uriLike `suchThat` T.all isAscii) $ \s ->
          either
            errorBundlePretty
            (const "")
            (parse uripBs "" (TE.encodeUtf8 s))
            `shouldBe` either errorBundlePretty (const "") (parse urip "" s)
  describe "emptyURI" $ do
    it "parsing of empty input produces emptyURI" $
      URI.mkURI "" `shouldReturn` URI.emptyURI
    context "rendering of emptyURI produces empty output" $ do
      it "with render" $
        URI.render URI.emptyURI `shouldBe` ""
      it "with renderBs" $
        URI.renderBs URI.emptyURI `shouldBe` ""
      it "with renderStr" $
        URI.renderStr URI.emptyURI `shouldBe` ""
  describe "makeAbsolute" $ do
    context "when given URI already has scheme" $
      it "returns that URI unchanged" $
        property $ \scheme uri ->
          isJust (uriScheme uri) ==>
            uriScheme (URI.makeAbsolute scheme uri) `shouldBe` uriScheme uri
    context "when given URI has no scheme" $ do
      it "sets the specified scheme" $
        property $ \scheme uri ->
          isNothing (uriScheme uri) ==>
            uriScheme (URI.makeAbsolute scheme uri) `shouldBe` Just scheme
      it "keeps the colons of the first segment percent-encoded" $ do
        scheme <- URI.mkScheme "s"
        uri <- URI.mkURI "a%3Ab/c:d"
        URI.render (URI.makeAbsolute scheme uri) `shouldBe` "s:a%3Ab/c:d"
  describe "isPathAbsolute" $ do
    context "when URI has authority component" $
      it "returns True" $
        property $ \uri auth ->
          URI.isPathAbsolute (uri{uriAuthority = Right auth}) `shouldBe` True
    context "when URI has no authority component" $
      it "return what is inside of Left in uriAuthority" $
        property $ \uri b ->
          URI.isPathAbsolute (uri{uriAuthority = Left b}) `shouldBe` b
  describe "mkScheme" $ do
    it "accepts valid schemes" $ do
      URI.mkScheme "http" `shouldRText` "http"
      URI.mkScheme "HTTPS" `shouldRText` "https"
      URI.mkScheme "mailto" `shouldRText` "mailto"
      URI.mkScheme "a+-." `shouldRText` "a+-."
    it "rejects invalid schemes" $ do
      URI.mkScheme "123" `shouldThrow` (== RTextException Scheme "123")
      URI.mkScheme "схема" `shouldThrow` (== RTextException Scheme "схема")
      URI.mkScheme "+-." `shouldThrow` (== RTextException Scheme "+-.")
  describe "mkHost" $ do
    it "accepts valid IPv4 literals" $ do
      URI.mkHost "127.0.0.1" `shouldRText` "127.0.0.1"
      URI.mkHost "198.98.43.23" `shouldRText` "198.98.43.23"
    it "accepts valid IPv6 literals" $ do
      URI.mkHost "[0123:4567:89ab:cdef:0:0:0:0]"
        `shouldRText` "[0123:4567:89ab:cdef:0:0:0:0]"
      URI.mkHost "[0123::4567:89ab]"
        `shouldRText` "[0123::4567:89ab]"
      URI.mkHost "[::0123:4567:89ab]"
        `shouldRText` "[::0123:4567:89ab]"
      URI.mkHost "[0123:4567:89ab::]"
        `shouldRText` "[0123:4567:89ab::]"
      URI.mkHost "[::]" `shouldRText` "[::]"
      URI.mkHost "[::FFFF:192.0.2.128]" `shouldRText` "[::ffff:192.0.2.128]"
      URI.mkHost "[1:2:3:4:5:6:1.2.3.4]"
        `shouldRText` "[1:2:3:4:5:6:1.2.3.4]"
    it "rejects invalid IPv6 literals"
      $ forM_
        [ "[0123:4567:89ab]",
          "[0123::4567:89ab::]",
          "[:1:2]",
          "[1:::2]",
          "[1:2:3:4:5:6:7:1.2.3.4]",
          "[1.2.3.4::]",
          "[::256.1.1.1]",
          "[::01.2.3.4]"
        ]
      $ \h -> URI.mkHost h `shouldThrow` (== RTextException Host h)
    modifyMaxSuccess (const 10000) $
      it "accepts IPv6 literals as RFC 3986 says" $
        forAll ipv6Like $ \s ->
          isJust (URI.mkHost ("[" <> T.pack s <> "]")) `shouldBe` isIPv6 s
    it "accepts valid IP future literals" $ do
      URI.mkHost "[va.something]" `shouldRText` "[va.something]"
      URI.mkHost "[v1.123-456]" `shouldRText` "[v1.123-456]"
      URI.mkHost "[v1a.something]" `shouldRText` "[v1a.something]"
      URI.mkHost "[V1.something]" `shouldRText` "[v1.something]"
    it "rejects invalid IP future literals" $
      URI.mkHost "[vv.something]"
        `shouldThrow` (== RTextException Host "[vv.something]")
    it "accepts valid domain names" $ do
      URI.mkHost "LOCALHOST" `shouldRText` "localhost"
      URI.mkHost "github.com" `shouldRText` "github.com"
      URI.mkHost "foo.example.com" `shouldRText` "foo.example.com"
      URI.mkHost "104.155.144.4.sslip.io" `shouldRText` "104.155.144.4.sslip.io"
      URI.mkHost "юникод.рф" `shouldRText` "юникод.рф"
      URI.mkHost "" `shouldRText` ""
      URI.mkHost "." `shouldRText` "."
      URI.mkHost "my-host." `shouldRText` "my-host."
      URI.mkHost "auth_service" `shouldRText` "auth_service"
    it "accepts any character that is not ASCII in domain names" $ do
      URI.mkHost "cafe\769.fr" `shouldRText` "cafe\769.fr"
      URI.mkHost "\304stanbul" `shouldRText` "i\775stanbul"
      URI.mkHost "i\10084.ws" `shouldRText` "i\10084.ws"
      URI.mkHost "col\183legi.cat" `shouldRText` "col\183legi.cat"
      URI.mkHost "\8364.com" `shouldRText` "\8364.com"
    it "accepts the hosts that it makes" $
      property $ \(host :: URI.RText 'Host) ->
        URI.mkHost (URI.unRText host) `shouldReturn` host
    it "accepts sub-delimiters in domain names" $ do
      URI.mkHost ")something" `shouldRText` ")something"
      URI.mkHost "a,b;C=d" `shouldRText` "a,b;c=d"
    it "rejects invalid hosts" $
      forM_ ["some@thing", "some/thing", "some thing"] $ \h ->
        URI.mkHost h `shouldThrow` (== RTextException Host h)
  describe "mkUsername" $
    it "lifts any text into username" $
      property $ \txt ->
        URI.unRText (URI.mkUsername txt) `shouldBe` txt
  describe "mkPassword" $
    it "lifts any text into password" $
      property $ \txt ->
        URI.unRText (URI.mkPassword txt) `shouldBe` txt
  describe "mkPathPiece" $
    it "lifts any text into path piece" $
      property $ \txt ->
        URI.unRText (URI.mkPathPiece txt) `shouldBe` txt
  describe "mkQueryKey" $
    it "lifts any text into query key" $
      property $ \txt ->
        URI.unRText (URI.mkQueryKey txt) `shouldBe` txt
  describe "mkQueryValue" $
    it "lifts any text into query value" $
      property $ \txt ->
        URI.unRText (URI.mkQueryValue txt) `shouldBe` txt
  describe "mkFragment" $
    it "lifts any text into fragment" $
      property $ \txt ->
        URI.unRText (URI.mkFragment txt) `shouldBe` txt
  describe "parse and render" $
    it "parser and render are consistent" $
      property $ \uri ->
        shouldParse' (URI.render uri) uri
  describe "parseBs and renderBs" $
    it "parser and render are consistent" $
      property $ \uri ->
        shouldParseBs (URI.renderBs uri) uri
  describe "renderBs and renderStr" $
    it "agree with render" $
      property $ \uri -> do
        URI.renderBs uri `shouldBe` TE.encodeUtf8 (URI.render uri)
        URI.renderStr uri `shouldBe` T.unpack (URI.render uri)
  describe "parse" $ do
    it "rejects Unicode in scheme" $
      parse urip "" "что:something"
        `shouldFailWith` err
          0
          ( mconcat
              [ utok 'ч',
                etok '#',
                etok '/',
                etoks "//",
                etok '?',
                elabel "ASCII alpha character",
                elabel "path piece",
                eeof
              ]
          )
    it "rejects Unicode in host" $ do
      let s = "https://юникод.рф"
      parse urip "" s
        `shouldFailWith` err
          8
          ( mconcat
              [ utok 'ю',
                etok '#',
                etok '%',
                etok '.',
                etok '/',
                etok ':',
                etok '?',
                etok '[',
                elabel "sub-delimiter",
                elabel "unreserved character",
                elabel "username",
                eeof
              ]
          )
    it "rejects Unicode in path" $ do
      let s = "https://github.com/марк"
      parse urip "" s
        `shouldFailWith` err
          19
          ( mconcat
              [ utok 'м',
                etok '#',
                etok '/',
                etok '?',
                elabel "path piece",
                eeof
              ]
          )
    it "parses URIs with sub-domains that look like IPv4" $ do
      let root = URI.mkPathPiece ""
      scheme <- URI.mkScheme "https"
      host <- URI.mkHost "104.155.144.4.sslip.io"
      let s = "https://104.155.144.4.sslip.io:443/"
      parse urip "" s
        `shouldParse` URI
          { uriScheme = Just scheme,
            uriAuthority =
              Right
                URI.Authority
                  { URI.authUserInfo = Nothing,
                    URI.authHost = host,
                    URI.authPort = Just 443
                  },
            uriPath = [root],
            uriQuery = [],
            uriFragment = Nothing
          }
    it "parses URIs with empty authority" $ do
      scheme <- URI.mkScheme "file"
      let ppetc = URI.mkPathPiece "etc"
      let pphosts = URI.mkPathPiece "hosts"
      host <- URI.mkHost ""
      let s = "file:///etc/hosts"
      parse urip "" s
        `shouldParse` URI
          { uriScheme = Just scheme,
            uriAuthority =
              Right
                URI.Authority
                  { URI.authUserInfo = Nothing,
                    URI.authHost = host,
                    URI.authPort = Nothing
                  },
            uriPath = [ppetc, pphosts],
            uriQuery = [],
            uriFragment = Nothing
          }
    it "keeps an empty query parameter before the first one" $ do
      uri <- mkTestURI
      let empty' = URI.QueryFlag (URI.mkQueryKey "")
      let s =
            "https://mark%3a%40:secret:%40@github.com:443/mrkkrp/modern-uri%2B:@?&foo:@=bar+:@#fragment:@"
      parse urip "" s `shouldParse` uri{uriQuery = empty' : uriQuery uri}
    it "treats gracefully percent-encoded sequences that are not UTF-8 encoded Text" $ do
      let s = "https://foo%f0bar"
      parse urip "" s
        `shouldFailWith` err
          8
          ( mconcat
              [ utoks "foo%f0bar",
                elabel "host that can be decoded as UTF-8",
                strayHints
                  [ etok '%',
                    etok '.',
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "reports usernames that are not UTF-8" $
      parse urip "" "http://caf%C3@example.com/"
        `shouldFailWith` err
          7
          ( mconcat
              [ utoks "caf%C3",
                elabel "username that can be decoded as UTF-8",
                strayHints
                  [ etok '%',
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "reports passwords that are not UTF-8" $
      parse urip "" "http://user:caf%C3@example.com/"
        `shouldFailWith` err
          12
          ( mconcat
              [ utoks "caf%C3",
                elabel "password that can be decoded as UTF-8",
                strayHints
                  [ etok '%',
                    etok ':',
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "rejects ports that do not fit in Word" $ do
      let port = show (toInteger (maxBound :: Word) + 1)
      parse urip "" ("http://a:" <> T.pack port <> "/")
        `shouldFailWith` err
          9
          ( mconcat
              [ utoks (T.pack port),
                elabel "digit",
                elabel ("port number from 0 to " <> show (maxBound :: Word))
              ]
          )
  describe "parseBs" $ do
    it "rejects Unicode in scheme" $
      parse uripBs "" (TE.encodeUtf8 "что:something")
        `shouldFailWith` err
          0
          ( mconcat
              [ utok 0xd1,
                etok 35,
                etok 47,
                etoks "//",
                etok 63,
                elabel "ASCII alpha character",
                elabel "path piece",
                eeof
              ]
          )
    it "rejects Unicode in host" $
      parse uripBs "" (TE.encodeUtf8 "https://юникод.рф")
        `shouldFailWith` err
          8
          ( mconcat
              [ utok 0xd1,
                etok 35,
                etok 37,
                etok 46,
                etok 47,
                etok 58,
                etok 63,
                etok 91,
                elabel "sub-delimiter",
                elabel "unreserved character",
                elabel "username",
                eeof
              ]
          )
    it "rejects Unicode in path" $
      parse uripBs "" (TE.encodeUtf8 "https://github.com/марк")
        `shouldFailWith` err
          19
          ( mconcat
              [ utok 0xd0,
                etok 35,
                etok 47,
                etok 63,
                elabel "path piece",
                eeof
              ]
          )
    it "treats gracefully percent-encoded sequences that are not UTF-8" $
      parse uripBs "" "https://foo%f0bar"
        `shouldFailWith` err
          8
          ( mconcat
              [ utoks "foo%f0bar",
                elabel "host that can be decoded as UTF-8",
                strayHints
                  [ etok 37,
                    etok 46,
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "reports usernames that are not UTF-8" $
      parse uripBs "" "http://caf%C3@example.com/"
        `shouldFailWith` err
          7
          ( mconcat
              [ utoks "caf%C3",
                elabel "username that can be decoded as UTF-8",
                strayHints
                  [ etok 37,
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "reports passwords that are not UTF-8" $
      parse uripBs "" "http://user:caf%C3@example.com/"
        `shouldFailWith` err
          12
          ( mconcat
              [ utoks "caf%C3",
                elabel "password that can be decoded as UTF-8",
                strayHints
                  [ etok 37,
                    etok 58,
                    elabel "sub-delimiter",
                    elabel "unreserved character"
                  ]
              ]
          )
    it "rejects ports that do not fit in Word" $ do
      let port = show (toInteger (maxBound :: Word) + 1)
      parse uripBs "" ("http://a:" <> B8.pack port <> "/")
        `shouldFailWith` err
          9
          ( mconcat
              [ utoks (B8.pack port),
                elabel "digit",
                elabel ("port number from 0 to " <> show (maxBound :: Word))
              ]
          )
  describe "render" $ do
    it "sort of works" $
      fmap URI.render mkTestURI `shouldReturn` testURI
    context "when URI has scheme"
      $ it "does not escape colon in path components"
      $ (URI.render <$> URI.mkURI "https:/fir:st/se:cond")
        `shouldReturn` "https:/fir:st/se:cond"
    context "when URI is a network-path reference"
      $ it "does not escape colon in path components"
      $ (URI.render <$> URI.mkURI "//host/fir:st/se:cond")
        `shouldReturn` "//host/fir:st/se:cond"
    context "when URI is a relative-path reference" $
      it "escapes colon but only in the first path segment" $ do
        let firstSeg = URI.mkPathPiece "fir:st"
        let secondSeg = URI.mkPathPiece "se:cond"
        let uri =
              URI.emptyURI
                { uriPath = [firstSeg, secondSeg]
                }
        URI.render uri `shouldBe` "fir%3Ast/se:cond"
        URI.renderBs uri `shouldBe` "fir%3Ast/se:cond"
        URI.renderStr uri `shouldBe` "fir%3Ast/se:cond"
    context "when the scheme has +, -, and ."
      $ it "does not escape them"
      $ (URI.render <$> URI.mkURI "a+b.c-d:path")
        `shouldReturn` "a+b.c-d:path"
    context "when URI has the path /" $
      it "is rendered with the slash" $ do
        let uriWithSlash = "https://example.com/"
        uri <- URI.mkURI uriWithSlash
        URI.render uri `shouldBe` uriWithSlash
    context "when a path without authority begins with an empty segment" $
      it "is rendered so that it keeps no authority and its absoluteness" $
        forM_ [(True, "/.//evil.com"), (False, ".//evil.com")] $
          \(absolute, rendered) -> do
            let pieces = URI.mkPathPiece <$> ["", "evil.com"]
            let uri =
                  URI.emptyURI
                    { uriAuthority = Left absolute,
                      uriPath = pieces
                    }
            URI.render uri `shouldBe` rendered
            parsed <- URI.mkURI (URI.render uri)
            uriAuthority parsed `shouldBe` Left absolute
    context "when URI has no path" $
      it "is rendered without trailing slash" $ do
        let uriWithoutSlash = "https://example.com"
        uri <- URI.mkURI uriWithoutSlash
        URI.render uri `shouldBe` uriWithoutSlash
    context "when the scheme is mailto" $
      it "does not escape @ in the path" $ do
        let mailtoUri = "mailto:john.smith@example.org"
        uri <- URI.mkURI mailtoUri
        URI.render uri `shouldBe` mailtoUri
    context "when a path segment has @" $
      it "does not escape it whatever the scheme" $
        forM_ ["mailto", "cid", "http"] $ \s -> do
          scheme <- URI.mkScheme s
          let piece = URI.mkPathPiece "john.smith@example.org"
          let uri = URI.emptyURI{uriScheme = Just scheme, uriPath = [piece]}
          URI.render uri `shouldBe` s <> ":john.smith@example.org"
  describe "renderBs"
    $ it "sort of works"
    $ fmap URI.renderBs mkTestURI `shouldReturn` testURI
  describe "renderStr"
    $ it "sort of works"
    $ fmap URI.renderStr mkTestURI `shouldReturn` testURI
  describe "relativeTo" $ do
    let testResolution = resolves "http://a/b/c/d;p?q"
    context "when reference URI has no scheme" $
      forM_ resolutionTests $
        \(r, e) ->
          it ("resolves reference path \"" <> T.unpack r <> "\"") $
            testResolution r e
    context "when reference URI has scheme" $ do
      context "when the scheme is the same as the scheme of base URI"
        $ it "reference URI is preserved intact"
        $ testResolution "http:g" "http:g"
      context "when the scheme is different from the scheme of base URI"
        $ it "reference URI is preserved intact"
        $ testResolution "ftp:g" "ftp:g"
    context "when base URI has a trailing slash"
      $ forM_
        [ ("g", "http://a/b/c/g"),
          ("..", "http://a/b/"),
          ("", "http://a/b/c/"),
          ("?y", "http://a/b/c/?y")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "http://a/b/c/" r e
    context "when reference URI is the empty query"
      $ it "resolves it to the base with the empty query"
      $ resolves "http://a/b/c/d;p?q" "?" "http://a/b/c/d;p?"
    context "when reference URI is the path /"
      $ it "resolves it to the root of the base"
      $ resolves "http://a/b/c/d;p?q" "/" "http://a/"
    context "when base URI has the path /"
      $ forM_
        [ ("g", "http://a/g"),
          ("..", "http://a/"),
          ("", "http://a/"),
          ("?y", "http://a/?y")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "http://a/" r e
    context "when base URI has no path"
      $ forM_
        [ ("g", "http://a/g"),
          ("?y", "http://a?y"),
          ("", "http://a"),
          ("#s", "http://a#s"),
          ("a%3Ab", "http://a/a%3Ab")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "http://a" r e
    context "when base URI has an absolute path and no authority"
      $ forM_
        [ ("g", "file:/a/g"),
          ("/g", "file:/g"),
          ("?y", "file:/a/b?y")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "file:/a/b" r e
    context "when base URI has a relative path and no authority"
      $ forM_
        [ ("g", "urn:g"),
          ("#s", "urn:example:a#s")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "urn:example:a" r e
    context "when base URI has a rootless path with a slash"
      $ forM_
        [ ("g", "urn:a/g"),
          (".", "urn:a/"),
          ("..", "urn:/"),
          ("../g", "urn:/g"),
          ("../..", "urn:/")
        ]
      $ \(r, e) ->
        it ("resolves reference \"" <> T.unpack r <> "\"") $
          resolves "urn:a/b" r e
    context "when reference URI has a colon in its first segment"
      $ forM_
        [ ("a%3Ab", "http://a/b/c/a%3Ab"),
          ("a%3Ab/c:d", "http://a/b/c/a%3Ab/c:d"),
          ("./a:b", "http://a/b/c/a:b")
        ]
      $ \(r, e) ->
        it ("keeps how reference \"" <> T.unpack r <> "\" spells it") $
          testResolution r e
    context "when reference URI has an empty path"
      $ forM_
        [ ("", "http://a/b/./c/../d?q"),
          ("?y", "http://a/b/./c/../d?y"),
          ("#s", "http://a/b/./c/../d?q#s")
        ]
      $ \(r, e) ->
        it ("keeps the path of the base for \"" <> T.unpack r <> "\"") $
          resolves "http://a/b/./c/../d?q" r e
    it "agrees with section 5.2 of RFC 3986 on strings" $
      forAll ((,) <$> baseLike <*> referenceLike) $ \(b, r) -> do
        base <- URI.mkURI b
        reference <- URI.mkURI r
        fmap URI.render (URI.relativeTo reference base)
          `shouldBe` Just (normalize (resolve (normalize r) (normalize b)))
    context "when base URI has no scheme" $
      it "returns Nothing" $
        property $ \reference base ->
          isNothing (uriScheme base) ==>
            URI.relativeTo reference base `shouldBe` Nothing
    context "when base URI has scheme" $
      it "the resulting URI always has scheme" $
        property $ \reference base ->
          isJust (uriScheme base) ==> do
            let scheme = URI.relativeTo reference base >>= uriScheme
            scheme `shouldSatisfy` isJust

  describe "appendPath" $ do
    it "appends path segments to the path"
      $ forM_
        [ ("http://a/pub", ["some", "dir"], "http://a/pub/some/dir"),
          ("http://a/pub/", ["some", "dir"], "http://a/pub/some/dir"),
          ("http://a", ["b"], "http://a/b"),
          ("http://a/", ["b"], "http://a/b"),
          ("http://a/b//", ["c"], "http://a/b//c"),
          ("http://a/pub?q=1#f", ["b"], "http://a/pub/b?q=1#f"),
          ("http://a/pub", ["b", ""], "http://a/pub/b/"),
          ("http://a/pub/", [], "http://a/pub/"),
          ("/", ["a"], "/a"),
          ("a/b", ["c"], "a/b/c"),
          ("", ["a:b"], "a%3Ab")
        ]
      $ \(s, segments, e) -> do
        uri <- URI.mkURI s
        let pieces = URI.mkPathPiece <$> segments
        URI.render (URI.appendPath pieces uri) `shouldBe` e
    it "appends in steps as at once" $
      property $ \xs ys uri -> do
        let piece = URI.mkPathPiece "a"
        URI.appendPath ys (URI.appendPath (xs <> [piece]) uri)
          `shouldBe` URI.appendPath (xs <> [piece] <> ys) uri
  describe "ParseException" $
    it "is displayed as its parse error" $
      case parse urip "" "что-то" of
        Left b ->
          displayException (URI.ParseException b)
            `shouldBe` errorBundlePretty b
        Right _ -> expectationFailure "the parser succeeds"
  describe "ParseExceptionBs" $
    it "is displayed as its parse error" $
      case parse uripBs "" (TE.encodeUtf8 "что-то") of
        Left b ->
          displayException (URI.ParseExceptionBs b)
            `shouldBe` errorBundlePretty b
        Right _ -> expectationFailure "the parser succeeds"
  describe "RTextException"
    $ it "is displayed as the value and what it could not be lifted into"
    $ displayException (RTextException Scheme "1http")
      `shouldBe` "The value \"1http\" could not be lifted into a Scheme"
  describe "Show (RText l)" $ do
    it "shows the text" $
      property $ \(x :: URI.RText 'PathPiece) ->
        show x `shouldStartWith` show (URI.unRText x)
    it "shows the spelling where it differs from the text" $ do
      literal <- URI.mkURI "http://a/b;c"
      show (uriPath literal) `shouldBe` "[\"b;c\"]"
      encoded <- URI.mkURI "http://a/b%3Bc"
      show (uriPath encoded) `shouldBe` "[\"b;c\" spelled \"b%3Bc\"]"
      show (listToMaybe (uriPath encoded))
        `shouldBe` "Just (\"b;c\" spelled \"b%3Bc\")"
  describe "rtextSpelling" $ do
    it "spells text so that percent-decoding gives it back" $
      property $ \txt ->
        decoded (URI.rtextSpelling (URI.mkPathPiece txt)) `shouldBe` txt
    it "percent-encodes what the component cannot hold as it is" $ do
      URI.rtextSpelling (URI.mkPathPiece "a b;c@d") `shouldBe` "a%20b%3Bc@d"
      URI.rtextSpelling (URI.mkQueryValue "a b=c") `shouldBe` "a+b%3Dc"
      URI.rtextSpelling (URI.mkFragment "a b;c") `shouldBe` "a%20b;c"
    it "keeps the spelling of a parsed component"
      $ forM_
        [ ("http://a/b;c", "b;c"),
          ("http://a/b%3Bc", "b%3Bc"),
          ("http://a/b%3bc", "b%3Bc"),
          ("http://a/%7e", "~")
        ]
      $ \(s, spelling) -> do
        uri <- URI.mkURI s
        URI.rtextSpelling <$> uriPath uri `shouldBe` [spelling]
  describe "Hashable URI" $
    it "hashes equal URIs alike" $
      property $ \uri ->
        fmap hash (URI.mkURI (URI.render uri)) `shouldBe` Just (hash uri)

----------------------------------------------------------------------------
-- Helpers

-- | Check that a reference resolves against a base.
resolves ::
  -- | Base
  Text ->
  -- | Reference
  Text ->
  -- | Expected result
  Text ->
  Expectation
resolves b r e = do
  base <- URI.mkURI b
  reference <- URI.mkURI r
  expected <- URI.mkURI e
  URI.relativeTo reference base `shouldBe` Just expected

-- | The components of a URI reference.
data Components = Components
  { cScheme :: Maybe Text,
    cAuthority :: Maybe Text,
    cPath :: Text,
    cQuery :: Maybe Text,
    cFragment :: Maybe Text
  }
  deriving (Eq, Show)

-- | Split a URI reference into its components with the regular expression
-- of appendix B of RFC 3986.
components :: Text -> Components
components s0 = Components scheme authority path query fragment
  where
    (scheme, s1) =
      case T.break (`T.elem` ":/?#") s0 of
        (x, s)
          | not (T.null x),
            Just s' <- T.stripPrefix ":" s ->
              (Just x, s')
        _ -> (Nothing, s0)
    (authority, s2) =
      case T.stripPrefix "//" s1 of
        Just s -> first Just (T.break (`T.elem` "/?#") s)
        Nothing -> (Nothing, s1)
    (path, s3) = T.break (`T.elem` "?#") s2
    (query, s4) =
      case T.stripPrefix "?" s3 of
        Just s -> first Just (T.break (== '#') s)
        Nothing -> (Nothing, s3)
    fragment = T.stripPrefix "#" s4

-- | Recompose the components of a URI reference as section 5.3 of RFC 3986
-- says.
recompose :: Components -> Text
recompose (Components scheme authority path query fragment) =
  maybe "" (<> ":") scheme
    <> maybe "" ("//" <>) authority
    <> path
    <> maybe "" ("?" <>) query
    <> maybe "" ("#" <>) fragment

-- | Resolve a reference against a base as section 5.2 of RFC 3986 says.
--
-- Where the path of the target has no authority and begins with two
-- slashes, which RFC 3986 leaves unresolved since they would make an
-- authority, it puts the dot segment before the path as the renders do.
resolve ::
  -- | Reference
  Text ->
  -- | Base
  Text ->
  Text
resolve r b = recompose (guarded target)
  where
    rc = components r
    bc = components b
    target
      | isJust (cScheme rc) = rc{cPath = removeDots (cPath rc)}
      | isJust (cAuthority rc) =
          rc{cScheme = cScheme bc, cPath = removeDots (cPath rc)}
      | T.null (cPath rc) =
          rc
            { cScheme = cScheme bc,
              cAuthority = cAuthority bc,
              cPath = cPath bc,
              cQuery = maybe (cQuery bc) Just (cQuery rc)
            }
      | otherwise =
          rc
            { cScheme = cScheme bc,
              cAuthority = cAuthority bc,
              cPath =
                removeDots $
                  if "/" `T.isPrefixOf` cPath rc then cPath rc else merged
            }
    merged
      | isJust (cAuthority bc) && T.null (cPath bc) = "/" <> cPath rc
      | otherwise = T.dropWhileEnd (/= '/') (cPath bc) <> cPath rc
    guarded t
      | isNothing (cAuthority t),
        "//" `T.isPrefixOf` cPath t =
          t{cPath = "/." <> cPath t}
      | otherwise = t

-- | Remove dot segments from a path as section 5.2.4 of RFC 3986 says.
removeDots :: Text -> Text
removeDots = go ""
  where
    go out i
      | T.null i = out
      | Just i' <- T.stripPrefix "../" i = go out i'
      | Just i' <- T.stripPrefix "./" i = go out i'
      | Just i' <- T.stripPrefix "/./" i = go out ("/" <> i')
      | i == "/." = go out "/"
      | Just i' <- T.stripPrefix "/../" i = go (up out) ("/" <> i')
      | i == "/.." = go (up out) "/"
      | i == "." || i == ".." = out
      | otherwise =
          let (slash, i') =
                if "/" `T.isPrefixOf` i then T.splitAt 1 i else ("", i)
              (segment, rest) = T.break (== '/') i'
           in go (out <> slash <> segment) rest
    up out =
      case T.breakOnEnd "/" out of
        (kept, _) -> if T.null kept then "" else T.init kept

-- | Normalize a URI reference as section 6.2.2 of RFC 3986 lets one, save
-- for removing dot segments: write the scheme and the host in lower case,
-- decode percent-encoded unreserved characters, and write the other
-- percent-encodings in upper case.
--
-- Two other normalizations are those the parsers make: leaving out an
-- empty port, which section 6.2.3 of RFC 3986 recommends, and the leading
-- zeros of a port, which a 'Word' does not keep.
normalize :: Text -> Text
normalize s =
  recompose
    c
      { cScheme = T.toLower <$> cScheme c,
        cAuthority = authority <$> cAuthority c,
        cPath = encodings False (cPath c),
        cQuery = encodings False <$> cQuery c,
        cFragment = encodings False <$> cFragment c
      }
  where
    c = components s
    authority a =
      let (userinfo, hostport) =
            case T.breakOn "@" a of
              (x, rest) | not (T.null rest) -> (Just x, T.drop 1 rest)
              _ -> (Nothing, a)
          (host, port) =
            case T.breakOn "]" hostport of
              (x, rest) | "[" `T.isPrefixOf` x -> (x <> "]", T.drop 2 rest)
              _ -> T.drop 1 <$> T.breakOn ":" hostport
       in maybe "" ((<> "@") . encodings False) userinfo
            <> encodings True host
            <> if T.null port then "" else ":" <> decimal port
    decimal p =
      let p' = T.dropWhile (== '0') p
       in if T.null p' then "0" else p'
    encodings lower = T.pack . go . T.unpack
      where
        go ('%' : h : l : rest)
          | isAscii x && isAlphaNum x || x `elem` ("-._~" :: String) =
              caseOf x : go rest
          | otherwise = '%' : toUpper h : toUpper l : go rest
          where
            x = chr (digitToInt h * 16 + digitToInt l)
        go (x : rest) = caseOf x : go rest
        go [] = []
        caseOf = if lower then toLower else id

-- | What both parsers do, given a parser that runs one of them.
parsing :: (Text -> Either SomeException URI) -> Spec
parsing mk = do
  it "parses hosts that start with an IPv4 address" $
    forM_ ["104.155.144.4.sslip.io", "1.2.3.4-foo.example", "1.2.3.45x"] $
      \h -> do
        host <- URI.mkHost h
        uri <- parsed (mk ("http://" <> h <> "/"))
        uriAuthority uri
          `shouldBe` Right (URI.Authority Nothing host Nothing)
        let root = URI.mkPathPiece ""
        uriPath uri `shouldBe` [root]
  it "parses IPv6 literals"
    $ forM_
      [ "[0123:4567:89ab:cdef:0:0:0:0]",
        "[0123::4567:89ab]",
        "[::0123:4567:89ab]",
        "[0123:4567:89ab::]",
        "[::1]",
        "[::]",
        "[::ffff:192.0.2.128]",
        "[1:2:3:4:5:6:1.2.3.4]"
      ]
    $ \h -> do
      host <- URI.mkHost h
      uri <- parsed (mk ("http://" <> h <> ":80/"))
      fmap URI.authHost (uriAuthority uri) `shouldBe` Right host
  it "rejects invalid IPv6 literals"
    $ forM_
      [ "[0123:4567:89ab]",
        "[0123::4567:89ab::]",
        "[1:2:3:4:5:6:7:8:9]",
        "[:1:2]",
        "[1:::2]",
        "[1:2:3:4:5:6:7:1.2.3.4]",
        "[1.2.3.4::]",
        "[::256.1.1.1]",
        "[::01.2.3.4]"
      ]
    $ \h -> mk ("http://" <> h <> "/") `shouldSatisfy` isLeft
  modifyMaxSuccess (const 10000) $
    it "accepts IPv6 literals as RFC 3986 says" $
      forAll ipv6Like $ \s ->
        isRight (mk ("http://[" <> T.pack s <> "]/")) `shouldBe` isIPv6 s
  it "parses IP future literals" $
    forM_ ["[va.something]", "[v1.123-456]", "[vff.a:b]"] $ \h -> do
      host <- URI.mkHost h
      uri <- parsed (mk ("http://" <> h <> "/"))
      fmap URI.authHost (uriAuthority uri) `shouldBe` Right host
  it "rejects invalid IP future literals" $
    mk "http://[vv.something]/" `shouldSatisfy` isLeft
  it "decodes percent-encoding in upper and lower case" $ do
    uri <- parsed (mk "http://a/%C3%A9%c3%a9")
    let piece = URI.mkPathPiece "éé"
    uriPath uri `shouldBe` [piece]
  it "rejects percent-encoded sequences that are not UTF-8"
    $ forM_
      [ "http://caf%C3@example.com/",
        "http://user:caf%C3@example.com/",
        "http://caf%C3/",
        "http://example.com/caf%C3",
        "http://example.com/?caf%C3",
        "http://example.com/?q=caf%C3",
        "http://example.com/#caf%C3"
      ]
    $ \s -> mk s `shouldSatisfy` isLeft
  it "tells the empty path from the path / after an authority" $ do
    withoutSlash <- parsed (mk "https://example.com")
    withSlash <- parsed (mk "https://example.com/")
    let root = URI.mkPathPiece ""
    uriPath withoutSlash `shouldBe` []
    uriPath withSlash `shouldBe` [root]
  it "tells the empty path from the path / without an authority" $ do
    nothing <- parsed (mk "")
    slash <- parsed (mk "/")
    let root = URI.mkPathPiece ""
    (uriAuthority nothing, uriPath nothing) `shouldBe` (Left False, [])
    (uriAuthority slash, uriPath slash) `shouldBe` (Left True, [root])
  it "keeps empty path segments"
    $ forM_
      [ ("http://a//b", ["", "b"]),
        ("http://a/b/", ["b", ""]),
        ("//h//", ["", ""]),
        ("a//b/", ["a", "", "b", ""])
      ]
    $ \(s, segments) -> do
      uri <- parsed (mk s)
      let expected = URI.mkPathPiece <$> segments
      uriPath uri `shouldBe` expected
      URI.render uri `shouldBe` s
  it "keeps data URIs as they are"
    $ forM_
      [ "data:image/gif;base64,R0lGODlhAQABAPAAAP///wAAACH5BAEAAAAALAAAAAAB"
          <> "AAEAAAICRAEAOw==",
        "data:,A%20brief%20note",
        "data:text/plain;charset=utf-8,caf%C3%A9%20au%20lait",
        "data:application/vnd-xxx-query,select_vcount,fcol_from_fieldtable"
          <> "/local"
      ]
    $ \s -> do
      uri <- parsed (mk s)
      URI.render uri `shouldBe` s
  it "keeps cid and mid URIs as they are"
    $ forM_
      [ "cid:foo4*foo1@bar.net",
        "mid:960830.1639@XIson.com/partA.960830.1639@XIson.com"
      ]
    $ \s -> do
      uri <- parsed (mk s)
      URI.render uri `shouldBe` s
  it "tells the path / from the empty path after an authority"
    $ forM_
      [ ("file:///", [""]),
        ("file://", []),
        ("https://example.com/", [""]),
        ("https://example.com", [])
      ]
    $ \(s, segments) -> do
      uri <- parsed (mk s)
      URI.unRText <$> uriPath uri `shouldBe` segments
      URI.render uri `shouldBe` s
  it "accepts an empty port and leaves it out" $ do
    uri <- parsed (mk "http://example.com:/")
    fmap URI.authPort (uriAuthority uri) `shouldBe` Right Nothing
    URI.render uri `shouldBe` "http://example.com/"
  it "accepts empty usernames"
    $ forM_
      [ ("http://@example.com/", Nothing),
        ("http://:secret@example.com/", Just "secret")
      ]
    $ \(s, password) -> do
      uri <- parsed (mk s)
      let username = URI.mkUsername ""
      let expected = URI.mkPassword <$> password
      fmap URI.authUserInfo (uriAuthority uri)
        `shouldBe` Right (Just (URI.UserInfo username expected))
      URI.render uri `shouldBe` s
  it "accepts any query"
    $ forM_
      [ ("?", [flag ""]),
        ("?a=1&", [param "a" "1", flag ""]),
        ("?a&&b", [flag "a", flag "", flag "b"]),
        ("?&a", [flag "", flag "a"]),
        ("?=v", [param "" "v"]),
        ("?a=", [param "a" ""]),
        ("?a=b%3Dc", [param "a" "b=c"])
      ]
    $ \(s, query) -> do
      uri <- parsed (mk ("http://example.com/" <> s))
      uriQuery uri `shouldBe` query
      URI.render uri `shouldBe` "http://example.com/" <> s
  it "keeps how reserved characters are spelled"
    $ forM_
      [ "http://a/b;c=d",
        "http://a/b%3Bc",
        "http://a/x/%3A",
        "http://a/a@b",
        "http://a/?a=b=c",
        "http://a/?q=%20",
        "http://a/?q=a+b%2Bc",
        "http://a/#%3B",
        "mailto:a@b",
        "mailto:a%40b",
        "http://us%21er:p%3Bw@a/",
        "http://ex%2Cam.com/"
      ]
    $ \s -> do
      uri <- parsed (mk s)
      URI.render uri `shouldBe` s
      parsed (mk (URI.render uri)) `shouldReturn` uri
  it "tells reserved characters from their percent-encodings" $ do
    literal <- parsed (mk "http://a/b;c")
    encoded <- parsed (mk "http://a/b%3Bc")
    literal `shouldNotBe` encoded
  it "normalizes what RFC 3986 lets it"
    $ forM_
      [ ("http://a/%7e", "http://a/~"),
        ("http://a/%3b", "http://a/%3B"),
        ("HTTP://Ex%2cam.COM/", "http://ex%2Cam.com/"),
        ("http://%C3%89x.com/", "http://%C3%A9x.com/"),
        ("http://%c3%89%2cX.com/", "http://%C3%A9%2Cx.com/")
      ]
    $ \(s, normal) -> do
      uri <- parsed (mk s)
      URI.render uri `shouldBe` normal
      parsed (mk normal) `shouldReturn` uri
  it "accepts any character that is not ASCII in domain names" $
    forM_ ["http://i%E2%9D%A4.ws/", "http://col%C2%B7legi.cat/"] $ \s -> do
      uri <- parsed (mk s)
      URI.render uri `shouldBe` s
  it "rejects percent-encoded ASCII characters that hosts cannot hold" $
    forM_ ["http://exa%20mple.com/", "http://a%25b/", "http://a%2Fb/"] $
      \s -> mk s `shouldSatisfy` isLeft
  it "accepts sub-delimiters in domain names" $ do
    uri <- parsed (mk "http://a,b;c=d!/")
    host <- URI.mkHost "a,b;c=d!"
    fmap URI.authHost (uriAuthority uri) `shouldBe` Right host
    URI.render uri `shouldBe` "http://a,b;c=d!/"
  it "rejects a colon in the first segment of a relative-path reference" $
    forM_ ["::", ":a", ".:a", "1a:b", "%41:b"] $ \s ->
      mk s `shouldSatisfy` isLeft
  it "accepts a colon in other segments and after a scheme or a slash" $
    forM_ ["./a:b", "a/b:c", "/a:b", "a:b:c", "//h/a:b"] $ \s -> do
      uri <- parsed (mk s)
      parsed (mk (URI.render uri)) `shouldReturn` uri
  it "rejects a path without a slash after the authority" $ do
    mk "http://example.com:80a" `shouldSatisfy` isLeft
  it "accepts the greatest port that fits in Word" $ do
    let port = show (maxBound :: Word)
    uri <- parsed (mk ("http://a:" <> T.pack port))
    fmap URI.authPort (uriAuthority uri) `shouldBe` Right (Just maxBound)
  it "rejects ports that do not fit in Word" $ do
    let port = show (toInteger (maxBound :: Word) + 1)
    mk ("http://a:" <> T.pack port) `shouldSatisfy` isLeft
  modifyMaxSuccess (const 10000) $ do
    it "renders a URI reference as RFC 3986 normalizes it" $
      forAll representableReference $ \s -> do
        uri <- parsed (mk s)
        URI.render uri `shouldBe` normalize s
    it "splits a URI reference as appendix B of RFC 3986 does" $
      forAll representableReference $ \s -> do
        uri <- parsed (mk s)
        let c = components s
        URI.unRText <$> uriScheme uri `shouldBe` T.toLower <$> cScheme c
        isRight (uriAuthority uri) `shouldBe` isJust (cAuthority c)
        uriAuthority uri `shouldSatisfy` either (== absolute c) (const True)
        URI.unRText <$> uriPath uri
          `shouldBe` pathSegments (uriAuthority uri) c
        null (uriQuery uri) `shouldBe` isNothing (cQuery c)
        URI.unRText <$> uriFragment uri `shouldBe` decoded <$> cFragment c
  where
    absolute c = "/" `T.isPrefixOf` cPath c
    pathSegments authority c
      | T.null (cPath c) = []
      | isLeft authority && not (absolute c) =
          decoded <$> T.splitOn "/" (cPath c)
      | otherwise = decoded <$> drop 1 (T.splitOn "/" (cPath c))
    parsed = either throwIO return
    flag k = URI.QueryFlag (URI.mkQueryKey k)
    param k v = URI.QueryParam (URI.mkQueryKey k) (URI.mkQueryValue v)

-- | Text that looks like an IPv6 address, valid or not.
ipv6Like :: Gen String
ipv6Like = do
  n <- frequency [(3, choose (5, 8)), (1, choose (0, 9))]
  groups <- vectorOf n h16
  ipv4 <-
    elements
      [ [],
        ["192.0.2.128"],
        ["0.0.0.0"],
        ["256.1.1.1"],
        ["01.2.3.4"],
        ["1.2.3"]
      ]
  let parts = groups <> ipv4
  separators <-
    vectorOf
      (length parts - 1)
      (frequency [(40, return ":"), (3, return "::"), (1, return ":::")])
  leading <- edge
  trailing <- edge
  return (leading <> concat (interleave parts separators) <> trailing)
  where
    edge = frequency [(6, return ""), (2, return "::"), (1, return ":")]
    h16 = do
      n <- frequency [(12, choose (1, 4)), (1, return 5)]
      vectorOf n (elements "0123456789abcdefABCDEF")
    interleave (x : xs) ys = x : concat (zipWith (\y x' -> [y, x']) ys xs)
    interleave [] _ = []

-- | Whether a string is a URI reference by the grammar of RFC 3986.
isURIReference :: String -> Bool
isURIReference = matches (fst rfc3986)

-- | Whether a string is an IPv6 address by the grammar of RFC 3986.
isIPv6 :: String -> Bool
isIPv6 = matches (snd rfc3986)

-- | Whether a parser takes the whole string.
matches :: R.ReadP () -> String -> Bool
matches p = not . null . R.readP_to_S (p <* R.eof)

-- | The rules of RFC 3986 for a URI reference and for an IPv6 address,
-- transcribed one by one.
rfc3986 :: (R.ReadP (), R.ReadP ())
rfc3986 = (uriReference, ipv6Address)
  where
    uriReference = uri R.+++ relativeRef
    uri =
      scheme
        *> ch ':'
        *> hierPart
        *> opt (ch '?' *> query)
        *> opt (ch '#' *> fragment)
    hierPart =
      R.choice
        [ str "//" *> authority *> pathAbempty,
          pathAbsolute,
          pathRootless,
          pathEmpty
        ]
    relativeRef =
      relativePart
        *> opt (ch '?' *> query)
        *> opt (ch '#' *> fragment)
    relativePart =
      R.choice
        [ str "//" *> authority *> pathAbempty,
          pathAbsolute,
          pathNoscheme,
          pathEmpty
        ]
    scheme = alpha *> R.skipMany (alpha R.+++ digit R.+++ anyOf "+-.")
    authority =
      opt (userinfo *> ch '@') *> host *> opt (ch ':' *> port)
    userinfo =
      R.skipMany (regNameChar R.+++ anyOf ":")
    host = R.choice [ipLiteral, ipv4Address, regName]
    port = R.skipMany digit
    ipLiteral = ch '[' *> (ipv6Address R.+++ ipvFuture) <* ch ']'
    ipvFuture =
      anyOf "vV"
        *> R.skipMany1 hexDig
        *> ch '.'
        *> R.skipMany1 (unreserved R.+++ subDelims R.+++ anyOf ":")
    ipv6Address =
      R.choice
        [ times 6 (h16 <* ch ':') *> ls32,
          str "::" *> times 5 (h16 <* ch ':') *> ls32,
          upTo 0 *> str "::" *> times 4 (h16 <* ch ':') *> ls32,
          upTo 1 *> str "::" *> times 3 (h16 <* ch ':') *> ls32,
          upTo 2 *> str "::" *> times 2 (h16 <* ch ':') *> ls32,
          upTo 3 *> str "::" *> h16 *> ch ':' *> ls32,
          upTo 4 *> str "::" *> ls32,
          upTo 5 *> str "::" *> h16,
          upTo 6 <* str "::"
        ]
    -- [ *n( h16 ":" ) h16 ]
    upTo n =
      opt (R.choice [times k (h16 <* ch ':') | k <- [0 .. n]] *> h16)
    ls32 = (h16 *> ch ':' *> h16) R.+++ ipv4Address
    h16 = () <$ R.choice [times k hexDig | k <- [1 .. 4]]
    ipv4Address = decOctet *> times 3 (ch '.' *> decOctet)
    decOctet =
      R.choice
        [ digit,
          anyOf ['1' .. '9'] <* digit,
          ch '1' *> digit <* digit,
          ch '2' *> anyOf ['0' .. '4'] <* digit,
          str "25" *> anyOf ['0' .. '5']
        ]
    regName = R.skipMany regNameChar
    regNameChar = unreserved R.+++ pctEncoded R.+++ subDelims
    pathAbempty = R.skipMany (ch '/' *> segment)
    pathAbsolute =
      ch '/' *> opt (segmentNz *> R.skipMany (ch '/' *> segment))
    pathNoscheme = segmentNzNc *> R.skipMany (ch '/' *> segment)
    pathRootless = segmentNz *> R.skipMany (ch '/' *> segment)
    pathEmpty = return ()
    segment = R.skipMany pchar
    segmentNz = R.skipMany1 pchar
    segmentNzNc =
      R.skipMany1 (regNameChar R.+++ anyOf "@")
    pchar = regNameChar R.+++ anyOf ":@"
    query = R.skipMany (pchar R.+++ anyOf "/?")
    fragment = query
    pctEncoded = ch '%' *> hexDig *> hexDig
    unreserved = alpha R.+++ digit R.+++ anyOf "-._~"
    subDelims = anyOf "!$&'()*+,;="
    alpha = () <$ R.satisfy (\c -> isAscii c && isAlpha c)
    digit = () <$ R.satisfy isDigit
    hexDig = () <$ R.satisfy isHexDigit
    anyOf :: String -> R.ReadP ()
    anyOf cs = () <$ R.satisfy (`elem` cs)
    opt = R.option ()
    ch c = () <$ R.char c
    str :: String -> R.ReadP ()
    str t = () <$ R.string t
    times n p = () <$ R.count n p

-- | Whether a URI reference keeps within what the library can represent:
-- its percent-encoded bytes are UTF-8, those of its host decode to what
-- 'URI.mkHost' accepts, and its port fits in 'Word'.
representable :: Text -> Bool
representable s =
  not (T.isInfixOf "99999999999999999999" s)
    && all (< 128) (encodedBytes (withoutUtf8 s))
    && all inHost (encodedBytes (withoutUtf8 host))
  where
    -- The UTF-8 that the pieces of 'uriLike' percent-encode.
    withoutUtf8 t =
      foldr (\x -> T.replace x "") (T.toLower t) ["%c3%a9", "%e2%9d%a4"]
    host =
      case T.breakOn "@" <$> cAuthority (components s) of
        Nothing -> ""
        Just (authority, "") -> authority
        Just (_, rest) -> T.drop 1 rest
    inHost w =
      let x = chr w
       in isAscii x && isAlphaNum x || x `elem` ("-._~!$&'()*+,;=" :: String)

-- | The bytes that text percent-encodes.
encodedBytes :: Text -> [Int]
encodedBytes t =
  [ digitToInt h * 16 + digitToInt l
  | '%' : h : l : _ <- tails (T.unpack t),
    isHexDigit h,
    isHexDigit l
  ]

-- | Text that looks like a URI reference, made of the pieces that the
-- parsers tell apart.
uriLike :: Gen Text
uriLike = do
  scheme <- elements ["", "http:", "a+b.c-d:"]
  authority <- oneof [pure "", ("//" <>) <$> rest]
  (\x -> scheme <> authority <> x) <$> rest
  where
    rest = scale (`div` 4) (T.concat <$> listOf (elements pieces))
    pieces =
      [ "http:",
        "a+b.c-d:",
        "//",
        "/",
        "?",
        "#",
        "&",
        "=",
        "@",
        ":",
        ".",
        "..",
        "-",
        "_",
        "~",
        "+",
        "!",
        "'",
        "[",
        "]",
        "::",
        "v1.",
        "0",
        "1",
        "255",
        "256",
        "1.2.3.4",
        "99999999999999999999",
        "a",
        "Z",
        "%41",
        "%7E",
        "%2e",
        "%3A",
        "%3B",
        "%2F",
        "%3F",
        "%23",
        "%40",
        "%20",
        "%2B",
        "%3D",
        "%26",
        "%25",
        "%c3%a9",
        "%C3%A9",
        "%E2%9D%A4",
        "%c3",
        "%",
        "%g0",
        " ",
        "й"
      ]

-- | A URI reference that the parsers can represent.
representableReference :: Gen Text
representableReference =
  uriLike `suchThat` \s -> isURIReference (T.unpack s) && representable s

-- | Decode percent-encoded UTF-8.
decoded :: Text -> Text
decoded = TE.decodeUtf8 . B8.pack . go . T.unpack
  where
    go ('%' : h : l : rest) = x : go rest
      where
        x = chr (digitToInt h * 16 + digitToInt l)
    go (x : rest) = x : go rest
    go [] = []

-- | Text that looks like a URI reference whose path has dot segments, made
-- of the pieces that resolution tells apart.
referenceLike :: Gen Text
referenceLike =
  referenceWith ["", "", "", "/", "//h", "//h/", "s:", "S:/", "s://h"]

-- | Like 'referenceLike', but with a scheme.
baseLike :: Gen Text
baseLike =
  referenceWith ["s:", "s:/", "s://h", "s://h/", "S://U@H:08/"]

-- | A URI reference that begins with one of the given prefixes and is
-- valid, its path made of dot segments and other pieces.
referenceWith :: [Text] -> Gen Text
referenceWith prefixes = flip suchThat valid $ do
  prefix <- elements prefixes
  path <- T.intercalate "/" <$> scale (`div` 2) (listOf (elements segments))
  query <- elements ["", "?", "?y", "?y=/./x"]
  fragment <- elements ["", "#", "#s/../x"]
  return (prefix <> path <> query <> fragment)
  where
    -- The percent-encoded pieces are all representable but in a host.
    valid s =
      isURIReference (T.unpack s)
        && maybe True (T.all (/= '%')) (cAuthority (components s))
    segments =
      [ "",
        ".",
        "..",
        "%2E",
        "%2e%2E",
        "a",
        "b",
        ".a",
        "a.",
        "..a",
        "g;x=1",
        "%3B",
        "%3A",
        "%41",
        ":"
      ]

-- | Construct a test URI.
mkTestURI :: IO URI
mkTestURI = do
  scheme <- URI.mkScheme "https"
  let username = URI.mkUsername "mark:@"
  let password = URI.mkPassword "secret:@"
  host <- URI.mkHost "github.com"
  let path = URI.mkPathPiece <$> ["mrkkrp", "modern-uri+:@"]
  let k = URI.mkQueryKey "foo:@"
  let v = URI.mkQueryValue "bar :@"
  let fragment = URI.mkFragment "fragment:@"
  return
    URI
      { uriScheme = Just scheme,
        uriAuthority =
          Right
            URI.Authority
              { URI.authUserInfo =
                  Just
                    URI.UserInfo
                      { URI.uiUsername = username,
                        URI.uiPassword = Just password
                      },
                URI.authHost = host,
                URI.authPort = Just 443
              },
        uriPath = path,
        uriQuery = [URI.QueryParam k v],
        uriFragment = Just fragment
      }

-- | Polymorphic textual rendering of the 'URI' generated by 'mkTestURI'.
testURI :: IsString a => a
testURI =
  "https://mark%3A%40:secret:%40@github.com:443/mrkkrp/modern-uri%2B:@?foo:@=bar+:@#fragment:@"

-- | A utility wrapper around 'URI.parser'.
urip :: Parsec Void Text URI
urip = URI.parser <* eof

-- | A utility wrapper around 'URI.parserBs'.
uripBs :: Parsec Void ByteString URI
uripBs = URI.parserBs <* eof

-- | Combine expected items that Megaparsec before 10.0.0 adds to an error
-- reported at an offset other than the one where they were collected.
strayHints :: Stream s => [ET s] -> ET s
#if MIN_VERSION_megaparsec(10,0,0)
strayHints _ = mempty
#else
strayHints = mconcat
#endif

-- | Expect that the given action constructs 'URI.RText' with certain text
-- inside.
shouldRText ::
  -- | Action that produces refined text
  IO (URI.RText l) ->
  -- | Inner text to compare with
  Text ->
  Expectation
shouldRText rtext txt = do
  txt' <- rtext
  URI.unRText txt' `shouldBe` txt

-- | Expect that the specified input for parser will produce 'URI' equal to
-- a given one.
shouldParse' ::
  -- | Parser input
  Text ->
  -- | 'URI' to compare with
  URI ->
  Expectation
shouldParse' s a =
  case runParser urip "" s of
    Left e ->
      expectationFailure $
        "the parser is expected to succeed, but it failed with:\n"
          ++ errorBundlePretty e
    Right a' -> a' `shouldBe` a

-- | Similar to 'shouldParse'' but uses 'URI.parserBs' under the hood.
shouldParseBs ::
  -- | Parser input
  ByteString ->
  -- | 'URI' to compare with
  URI ->
  Expectation
shouldParseBs s a =
  case runParser uripBs "" s of
    Left e ->
      expectationFailure $
        "the parser is expected to succeed, but it failed with:\n"
          ++ errorBundlePretty e
    Right a' -> a' `shouldBe` a

-- | Test cases from section 5.4.1 from RFC 3986.
--
-- First item in the tuple is the relative path, the second is the expected
-- result. The base path is always @http://a/b/c/d;p?q@.
resolutionTests :: [(Text, Text)]
resolutionTests =
  [ -- Normal examples
    ("g:h", "g:h"),
    ("g", "http://a/b/c/g"),
    ("./g", "http://a/b/c/g"),
    ("g/", "http://a/b/c/g/"),
    ("/g", "http://a/g"),
    ("//g", "http://g"),
    ("?y", "http://a/b/c/d;p?y"),
    ("g?y", "http://a/b/c/g?y"),
    ("#s", "http://a/b/c/d;p?q#s"),
    ("g#s", "http://a/b/c/g#s"),
    ("g?y#s", "http://a/b/c/g?y#s"),
    (";x", "http://a/b/c/;x"),
    ("g;x", "http://a/b/c/g;x"),
    ("g;x?y#s", "http://a/b/c/g;x?y#s"),
    ("", "http://a/b/c/d;p?q"),
    (".", "http://a/b/c/"),
    ("./", "http://a/b/c/"),
    ("..", "http://a/b/"),
    ("../", "http://a/b/"),
    ("../g", "http://a/b/g"),
    ("../..", "http://a/"),
    ("../../", "http://a/"),
    ("../../g", "http://a/g"),
    -- Abnormal cases
    ("../../../g", "http://a/g"),
    ("../../../../g", "http://a/g"),
    -- Dot segments
    ("/./g", "http://a/g"),
    ("/../g", "http://a/g"),
    ("g.", "http://a/b/c/g."),
    (".g", "http://a/b/c/.g"),
    ("g..", "http://a/b/c/g.."),
    ("..g", "http://a/b/c/..g"),
    -- Nonsensical forms of the "." and ".."
    ("./../g", "http://a/b/g"),
    ("./g/.", "http://a/b/c/g/"),
    ("g/./h", "http://a/b/c/g/h"),
    ("g/../h", "http://a/b/c/h"),
    ("g;x=1/./y", "http://a/b/c/g;x=1/y"),
    ("g;x=1/../y", "http://a/b/c/y"),
    -- Query and/or fragment components
    ("g?y/./x", "http://a/b/c/g?y/./x"),
    ("g?y/../x", "http://a/b/c/g?y/../x"),
    ("g#s/./x", "http://a/b/c/g#s/./x"),
    ("g#s/../x", "http://a/b/c/g#s/../x")
  ]
