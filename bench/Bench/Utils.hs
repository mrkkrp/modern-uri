{-# LANGUAGE OverloadedStrings #-}

-- | Helpers shared by the benchmarks.
module Bench.Utils
  ( -- * Inputs
    shapes,
    failures,
    corpus,
    uri,

    -- * Evaluation
    deep,
  )
where

import Data.Data (Data, gmapQ)
import Data.Text (Text)
import Data.Text qualified as T

import Text.URI (URI)
import Text.URI qualified as URI

-- | URI references of every shape that the parsers and the renders tell
-- apart, by name.
shapes :: [(String, Text)]
shapes =
  [ ( "full",
      "https://mark:secret@github.com:443\
      \/mrkkrp/modern-uri?foo=bar#fragment"
    ),
    ("empty", ""),
    ("scheme", "mailto:john.smith@example.org"),
    ( "custom scheme",
      "com.googleusercontent.apps.123-abc:/oauth2redirect"
    ),
    ("relative path", "docs/guide/index.html"),
    ("absolute path", "/usr/local/share/doc/modern-uri/README.md"),
    ("dot segments", "../../images/./logo.png"),
    ("escaped colon", "this%3Athat/other"),
    ("host", "http://example.com"),
    ("username", "ftp://john.doe%40example.org@ftp.example.org/pub/"),
    ("password", "svn+ssh://git:hunter2@git.example.org/repo.git"),
    ("port", "http://localhost:8080/api/v1"),
    ("IPv4", "http://192.168.100.200/index.html"),
    ("IPv4 out of range", "http://192.168.100.256/index.html"),
    ("IPv6", "http://[2001:db8::ff00:42:8329]:8080/"),
    ("IPv6 full", "http://[2001:db8:85a3:0:0:8a2e:370:7334]/"),
    ("IPv6 loopback", "http://[::1]/"),
    ("IPv6 prefix", "http://[2001:db8::]/"),
    ("IPv6 unspecified", "http://[::]/"),
    ("IPv6 with IPv4", "http://[::ffff:192.0.2.128]/"),
    ("IPvFuture", "http://[v7.fe80::a+en1]/"),
    ("empty host", "file:///etc/hosts"),
    ( "encoded host",
      "http://%D0%BF%D1%80%D0%B8%D0%BC%D0%B5%D1%80.%D1%80%D1%84/"
    ),
    ("hyphenated host", "https://my-host.example--domain.org/"),
    ("trailing slash", "https://example.com/~mark/projects/"),
    ("empty pieces", "https://example.com//a//b//"),
    ( "query",
      "https://example.com/search?q=modern+uri&lang=en&safe&page=2"
    ),
    ("query flags", "?&debug&verbose&key="),
    ("fragment", "https://example.com/app#/users/42?tab=profile"),
    ( "delimiters",
      "http://!$&'()*+,;=:!$&'()*+,;=:@example.com/!$&'()*+,;=:@\
      \?!$'()*,;:@/?=!$'()*,;:@/?#!$&'()*+,;=:@/?"
    ),
    ( "percent-encoded",
      "https://example.com/%E3%81%93%E3%82%93/caf%c3%a9\
      \?q=%F0%9F%98%80#%c3%a9t%C3%A9"
    ),
    ( "long",
      "https://www.example.com/shop/electronics/computers/laptops/12345\
      \?utm_source=newsletter&utm_medium=email&utm_campaign=winter_sale\
      \&utm_term=laptop&utm_content=banner&sort=price&order=asc&page=3\
      \&per_page=50&filter%5Bbrand%5D=acme&filter%5Bram%5D=16GB#reviews"
    )
  ]

-- | Inputs that the parsers reject, by name.
failures :: [(String, Text)]
failures =
  [ ("invalid UTF-8", "https://example.com/caf%C3"),
    ("invalid IPv6", "http://[1::2::3]/"),
    ("invalid percent-encoding", "https://example.com/%G0"),
    ("invalid character", "https://example.com/a b")
  ]

-- | Every shape, repeated.
corpus :: [Text]
corpus = concat (replicate 20 (snd <$> shapes))

-- | Parse a URI reference that is known to be valid.
uri :: Text -> URI
uri s =
  case URI.mkURI s of
    Left e -> error (T.unpack s <> ": " <> show e)
    Right x -> x

-- | Evaluate a value to normal form through its 'Data' instance.
deep :: Data a => a -> ()
deep x = x `seq` foldr seq () (gmapQ deep x)
