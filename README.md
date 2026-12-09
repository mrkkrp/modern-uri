# Modern URI

[![License BSD3](https://img.shields.io/badge/license-BSD3-brightgreen.svg)](https://opensource.org/licenses/BSD-3-Clause)
[![Hackage](https://img.shields.io/hackage/v/modern-uri.svg?style=flat)](https://hackage.haskell.org/package/modern-uri)
[![Stackage Nightly](https://www.stackage.org/package/modern-uri/badge/nightly)](https://www.stackage.org/nightly/package/modern-uri)
[![Stackage LTS](https://www.stackage.org/package/modern-uri/badge/lts)](https://www.stackage.org/lts/package/modern-uri)

* [Features](#features)
* [Quick start](#quick-start)
    * [Construction of `URI`s](#construction-of-uris)
    * [Inspection and manipulation](#inspection-and-manipulation)
    * [Rendering](#rendering)
* [Differences from RFC 3986](#differences-from-rfc-3986)
* [Contribution](#contribution)
* [License](#license)

This is a modern library for working with URIs in Haskell as per RFC 3986:

https://tools.ietf.org/html/rfc3986

## Features

* Correct by construction `URI` data type. The correctness is ensured by
  making sure that every sub-component of the `URI` record cannot be
  invalid.
* Textual components in the `URI` data type are represented as `Text` rather
  than `ByteString`, because they are percent-decoded and so they can
  contain characters outside of the ASCII range (i.e. Unicode). This allows
  for easier manipulation of `URI`s, while encoding and decoding headaches
  are handled by the parsers and renderers for you.
* Every component also remembers how it is spelled in the URI, so a parsed
  URI renders back as it was written, except for the normalization that RFC
  3986 allows. Two `URI`s are equal when RFC 3986 deems them equivalent,
  with the few exceptions listed in [Differences from RFC
  3986](#differences-from-rfc-3986).
* Absolute and relative URIs differ only by the scheme component: if it's
  `Nothing`, then the URI is relative, otherwise it's absolute.
* The parsers normalize URIs as RFC 3986 allows: they convert the scheme and
  the host to lower case, write percent-encodings in upper case, and decode
  percent-encoded unreserved characters. `mkScheme` and `mkHost` also
  convert to lower case. So in a sense URIs are also “normalized by
  construction” to some extent.

## Quick start

### Construction of `URI`s

The smart constructor `mkURI` parses a `URI`:

```haskell
λ> :set -XOverloadedStrings
λ> import qualified Text.URI as URI
λ> uri <- URI.mkURI "https://example.org"
λ> uri
URI
  { uriScheme = Just "https",
    uriAuthority =
      Right
        ( Authority
            { authUserInfo = Nothing,
              authHost = "example.org",
              authPort = Nothing
            }
        ),
    uriPath = [],
    uriQuery = [],
    uriFragment = Nothing
  }
```

If the argument of `mkURI` is not a valid URI, then an exception will be
thrown. The exception will contain full context and the actual parse error.
The Megaparsec parsers behind `mkURI` are available too, `parser` for strict
`Text` and `parserBs` for strict `ByteString`.

The same `URI` can be assembled from its components:

```haskell
λ> scheme <- URI.mkScheme "https"
λ> host <- URI.mkHost "example.org"
λ> let uri = URI.URI (Just scheme) (Right (URI.Authority Nothing host Nothing)) [] [] Nothing
```

In this library we use quite a few refined text values. They only can be
constructed by using smart constructors. `mkScheme` and `mkHost` check their
argument: `mkScheme :: MonadThrow m => Text -> m (RText 'Scheme)` throws an
exception if its argument is not a valid scheme. Note that monads such as
`Maybe` are also instances of the `MonadThrow` type class, and so these
smart constructors can be used in a pure environment as well. The other
components can hold any text, so their smart constructors, such as
`mkPathPiece :: Text -> RText 'PathPiece`, cannot fail, and their text is
percent-encoded where needed in the rendered URI.

If a `URI` or a refined text value is known at compile time, the
quasi-quoters of the `Text.URI.QQ` module can construct it, so that an
invalid one is a compilation error rather than an exception:

```haskell
λ> :set -XQuasiQuotes
λ> import qualified Text.URI.QQ as QQ
λ> let uri = [QQ.uri|https://example.org|]
```

### Inspection and manipulation

Although one could use record syntax directly, possibly with language
extensions like `RecordWildcards`, the best way to inspect and edit parts of
`URI` is with the lenses of the `Text.URI.Lens` module:

```haskell
λ> import Text.URI.Lens
λ> uri <- URI.mkURI "https://example.com/some/path?foo=bar&baz=quux&foo=foo"
λ> uri ^. uriScheme
Just "https"
λ> uri ^? uriAuthority . _Right . authHost
Just "example.com"
λ> uri ^. isPathAbsolute
True
λ> uri ^. uriPath
["some","path"]
λ> let k = URI.mkQueryKey "foo"
λ> uri ^.. uriQuery . queryParam k
["bar","foo"]
-- etc.
```

`Text.URI` also has functions for common changes: `relativeTo` resolves a
reference against a base `URI` as RFC 3986 says, `makeAbsolute` adds a
scheme to a `URI` that lacks one, and `appendPath` appends segments to a
path.

### Rendering

`render`, `renderBs`, and `renderStr` render a `URI` to strict `Text`,
strict `ByteString`, and `String`, while `render'`, `renderBs'`, and
`renderStr'` give a text `Builder`, a byte string `Builder`, and `ShowS` for
when the `URI` is part of a bigger output:

```haskell
λ> uri <- URI.mkURI "https://example.org/posts.html"
λ> URI.render uri
"https://example.org/posts.html"
λ> URI.renderBs uri
"https://example.org/posts.html"
λ> URI.renderStr uri
"https://example.org/posts.html"
```

## Differences from RFC 3986

The parsers accept exactly the URI references of RFC 3986 that a `URI` can
represent, and parsing a URI and rendering it back gives the URI as RFC 3986
normalizes it. The test suite checks the parsers against the grammar of RFC
3986, and the renderers and `relativeTo` against its algorithms run on
strings. These are the differences that remain:

* The parsers reject three kinds of valid URIs:
  * those with percent-encoded bytes that are not UTF-8, such as `%FF`,
    since components are `Text`;
  * those whose host percent-encodes an ASCII character that `mkHost` does
    not accept, such as `exa%20mple.com`;
  * those whose port does not fit in `Word`.
* A port loses its leading zeros, so `:080` becomes `:80`, since it is a
  `Word`.
* A host is converted to lower case with the Unicode rules, even where it
  percent-encodes a character that is not ASCII, so `%C3%89` (`É`) becomes
  `%C3%A9` (`é`), while the case normalization of RFC 3986 does not reach
  into percent-encoded bytes.
* The query is split into parameters at `&` and `=`, and `+` stands for a
  space in the text of its keys and values, as in HTML forms, since RFC 3986
  does not define the structure of the query. A parsed query still renders
  as it was written.
* A path without an authority that begins with an empty segment is rendered
  after `/.` or `./`, as in `/.//a`, since `//` would start an authority.
  RFC 3986 leaves this case open, and removing dot segments gives the path
  back.

Equality of `URI`s follows the case and percent-encoding normalization of
RFC 3986 and leaves out an empty port, as section 6.2.3 recommends, but it
does not remove dot segments or apply the rules of particular schemes:
`http://a/./b` and `http://a/b`, as well as `http://example.com` and
`http://example.com/`, are different `URI`s.

## Contribution

Issues, bugs, and questions may be reported in [the GitHub issue tracker for
this project](https://github.com/mrkkrp/modern-uri/issues).

Pull requests are also welcome.

## License

Copyright © 2017–present Mark Karpov

Distributed under the BSD 3-clause license.
