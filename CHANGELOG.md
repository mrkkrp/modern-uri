## Modern URI 1.0.0.1

* Works with Megaparsec 10. [PR
  123](https://github.com/mrkkrp/modern-uri/pull/123).

## Modern URI 1.0.0.0

### RFC 3986 conformance

* `uriPath` is now `[RText 'PathPiece]`, the segments of the path as RFC
  3986 has them, empty ones included: each segment of an absolute path
  follows a slash, so `/` is `[""]` and a trailing slash is a final empty
  segment. So `https://example.com/` and `https://example.com`, as well as
  `http://a//b` and `http://a/b`, are now parsed into different URIs and
  rendered as they were, and `relativeTo` keeps the slash of results such
  as `http://a/`. `mkPathPiece` now accepts the empty piece. Where code
  matched the old type, `Nothing` is now `[]` and `Just (slash, x :| xs)`
  is `x : xs`, followed by an empty piece if `slash` is `True`. [PR
  112](https://github.com/mrkkrp/modern-uri/pull/112), [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

* The `uriPath` lens is now lawful. It focuses on the segments that
  `uriPath` holds, so it views `http://a/b/` as `["b", ""]` rather than
  `["b"]`, and setting it no longer keeps the trailing slash of the old
  path. The `uriTrailingSlash` traversal is removed, since a trailing slash
  is now the last segment of the path: whether that segment is empty tells
  if there is one. [PR 112](https://github.com/mrkkrp/modern-uri/pull/112),
  [PR 117](https://github.com/mrkkrp/modern-uri/pull/117).

* `RText` now holds how a component is spelled in a URI along with its
  text, which in most cases is the text itself. The smart constructors
  percent-encode the text where needed, while the parsers keep the
  spelling of their input, normalized as RFC 3986 allows, so that a
  reserved character and its percent-encoding, as in `http://a/b;c` and
  `http://a/b%3Bc`, which RFC 3986 does not let stand for each other, no
  longer make equal `URI`s, and the renders write them back as they were,
  while `http://a/%7e` and `http://a/~` still make equal `URI`s. `Show`
  displays the spelling of a component where it differs from the text.
  [PR 117](https://github.com/mrkkrp/modern-uri/pull/117).

* `mkUsername` now accepts the empty username, and the parsers now accept
  user info with an empty username, as in `http://@example.com/` and
  `http://:secret@example.com/`, which RFC 3986 allows. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* The parsers and `mkHost` now accept sub-delimiters in registered names,
  as in `http://a,b;c=d/`, which RFC 3986 allows. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* `mkHost` and the parsers now accept any character that is not ASCII in
  a registered name, as RFC 3986 intends percent-encoded UTF-8 for, such
  as the symbol in `i❤.ws` and the middle dot in `col·legi.cat`, and the
  combining mark in `i̇stanbul`, which `mkHost` makes from `İstanbul`.
  [PR 116](https://github.com/mrkkrp/modern-uri/pull/116).

* The parsers and `mkHost` now accept IP future literals whose version
  has more than one hexadecimal digit or whose `v` is in upper case, as
  in `[v1a.x]` and `[V1.x]`, which RFC 3986 allows. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* The parsers and `mkHost` now accept the IPv6 address `::` and IPv6
  addresses that end with an IPv4 address, such as `::ffff:192.0.2.128`,
  and reject IPv6 addresses with a single leading colon or three colons in
  a row, such as `:1:2` and `1:::2`, as RFC 3986 says. [PR
  113](https://github.com/mrkkrp/modern-uri/pull/113).

* The ByteString parser no longer takes the IPv4 address at the start of a
  host such as `104.155.144.4.sslip.io` for the whole host and the rest of
  it for a path. [PR 111](https://github.com/mrkkrp/modern-uri/pull/111).

* The parsers now accept an empty port, as in `http://example.com:/`, and
  leave it out like no port, as RFC 3986 recommends. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* The parsers now reject ports that do not fit in `Word` instead of
  wrapping them around. [PR
  111](https://github.com/mrkkrp/modern-uri/pull/111).

* The parsers now reject a path that follows an authority without a slash,
  such as the `a` in `http://example.com:80a`, instead of inserting the
  slash. [PR 111](https://github.com/mrkkrp/modern-uri/pull/111).

* The parsers now reject a relative-path reference whose first segment has
  a colon, such as `.:a` or `1a:b`, which RFC 3986 does not allow, since
  the segment could be taken for a scheme. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* `mkQueryKey` now accepts the empty key, and the parsers now accept any
  query that RFC 3986 allows: the empty query (`?`), empty parameters
  between ampersands (`?a&&b`, `?a=1&`), empty keys (`?=v`), and `=` in
  values (`?a=b=c`). Every part of a query between ampersands is a
  parameter, so the empty query and an empty part, including one before a
  leading ampersand, which used to be dropped, are now flags with empty
  keys and are rendered as they were. [PR
  116](https://github.com/mrkkrp/modern-uri/pull/116).

* The renders now write percent-encoded octets with upper case hexadecimal
  digits, as RFC 3986 recommends. [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

* `mkPathPiece` now leaves `@` as it is, which RFC 3986 allows in a path
  segment, so the renders write it as it is in the path of any URI rather
  than only of a `mailto` one. [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

* The renders no longer percent-encode a colon in the first segment of an
  absolute-path reference, as in `/a:b`, which RFC 3986 only needs in a
  relative-path reference. [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

* `relativeTo` now follows section 5.2 of RFC 3986 where it did not: it
  keeps the path of the base as it is, dot segments included, for a
  reference with an empty path, and it removes dot segments from a
  relative path as RFC 3986 does, so `..` against `urn:a/b` resolves to
  `urn:/`. [PR 117](https://github.com/mrkkrp/modern-uri/pull/117).

* `relativeTo` and `makeAbsolute` now keep the colons that the first
  segment of a relative-path reference percent-encodes, as in `a%3Ab`,
  percent-encoded, rather than write them as they are once the result has
  a scheme, since RFC 3986 does not let a colon stand for its
  percent-encoding. [PR 117](https://github.com/mrkkrp/modern-uri/pull/117).

* `relativeTo` no longer takes the query of the base for the reference `/`.
  [PR 112](https://github.com/mrkkrp/modern-uri/pull/112).

### Performance

* The renders take 57–72% fewer instructions and allocate 30–60% less
  than in 0.3.6.1, since they write the spellings that components hold
  rather than percent-encode the components each time, and they no longer
  look up how to render through `reflection`. [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117), [PR
  121](https://github.com/mrkkrp/modern-uri/pull/121).

* The parsers allocate 7–10% less and take 1–5% fewer instructions than
  in 0.3.6.1: parsing IPv6 addresses and committing to user info only
  once an `@` follows it saves more than keeping the spellings of
  components costs. [PR 113](https://github.com/mrkkrp/modern-uri/pull/113),
  [PR 114](https://github.com/mrkkrp/modern-uri/pull/114), [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

* `relativeTo` takes 10–12% fewer instructions and allocates 16–20% less
  than in 0.3.6.1. [PR 112](https://github.com/mrkkrp/modern-uri/pull/112),
  [PR 117](https://github.com/mrkkrp/modern-uri/pull/117).

* Since `RText` holds the spelling of a component along with its text,
  the smart constructors other than `mkScheme` and `mkHost` now take the
  cost of percent-encoding, which the renders used to pay each time, and
  comparing, hashing, and lifting `RText` values takes longer. [PR
  117](https://github.com/mrkkrp/modern-uri/pull/117).

### Other

* The new `rtextSpelling` and its getter in `Text.URI.Lens` give how a
  refined text value is spelled in a URI, along with `unRText`, which gives
  its text, so that code that builds requests from a parsed `URI` can keep
  its spelling. [PR 122](https://github.com/mrkkrp/modern-uri/pull/122).

* The package now requires GHC 9.10 or later, the oldest GHC it is tested
  with. The lower bounds of its dependencies are the versions that come
  with GHC 9.10.1 and, for the others, the oldest versions that build and
  pass the tests with it.

* `modern-uri` no longer depends on `reflection` and `tagged`. [PR
  121](https://github.com/mrkkrp/modern-uri/pull/121).

* `mkUsername`, `mkPassword`, `mkPathPiece`, `mkQueryKey`, `mkQueryValue`,
  and `mkFragment` now return `RText l` rather than `m (RText l)` in a
  `MonadThrow` monad, since they accept any text, while `mkScheme` and
  `mkHost` still reject what is not a scheme or a host. Where code bound
  their results, `x <- mkPathPiece t` is now `let x = mkPathPiece t`,
  `traverse mkPathPiece` is now `fmap mkPathPiece`, and unwrapping such as
  `fromJust` or `fromMaybe (error …)` can go. [PR
  119](https://github.com/mrkkrp/modern-uri/pull/119).

* The new `appendPath` appends path segments to the path of a `URI`,
  taking all of it for a directory, unlike `relativeTo`, so that `some`
  and `subdir` appended to `https://example.org/pub` give
  `https://example.org/pub/some/subdir`. [PR
  118](https://github.com/mrkkrp/modern-uri/pull/118).

* The parsers now report a percent-encoded sequence in a username or a
  password that is not UTF-8 as such, instead of an error in the host or
  the port. [PR 114](https://github.com/mrkkrp/modern-uri/pull/114).

* The ByteString parser no longer lists `'-'` among what it expects in a
  host, which it already covers as an unreserved character. [PR
  115](https://github.com/mrkkrp/modern-uri/pull/115).

* The `Arbitrary` instances now generate schemes with `+`, `-`, and `.`,
  and IPv6 addresses with `::`, including the address `::` itself and
  addresses that end with an IPv4 address. [PR
  111](https://github.com/mrkkrp/modern-uri/pull/111), [PR
  113](https://github.com/mrkkrp/modern-uri/pull/113).

## Modern URI 0.3.6.1

* Host now can contain unreserved characters rather than simply alpha
  numeric ones, which was against RFC 3986. [Issue
  73](https://github.com/mrkkrp/modern-uri/issues/73).

## Modern URI 0.3.6.0

* Now colons are not escaped in paths, unless the `URI` in question is a
  URI-reference, in which case colons in the first path segment are escaped.
  See [RFC 3986, section
  3.3](https://www.rfc-editor.org/rfc/rfc3986#section-3.3). [Issue
  55](https://github.com/mrkkrp/modern-uri/issues/55).

## Modern URI 0.3.5.0

* Added `Hashable` instances for `URI`, `Authority`, `UserInfo`,
  `QueryParam`, `RText`.

## Modern URI 0.3.4.4

* The `mailto` scheme does not escape `@` in its paths (fixes the regression
  introduced in 0.3.4.3).

## Modern URI 0.3.4.3

* Percent encode delimiter characters and `@` that appear in a path
  component. [PR 47](https://github.com/mrkkrp/modern-uri/pull/47).

* Sub-domains that look like IPv4 can now be parsed. [Issue
  46](https://github.com/mrkkrp/modern-uri/issues/46).

## Modern URI 0.3.4.2

* Improved handling of percent-encoded sequences of bytes that cannot be
  decoded as UTF-8 text. Now friendly error messages are reported in these
  cases.

## Modern URI 0.3.4.1

* Works with GHC 9.0.1.

## Modern URI 0.3.4.0

* URIs with authority component and without path are now rendered without
  trailing slashes.

## Modern URI 0.3.3.1

* Works with `bytestring-0.11`.

## Modern URI 0.3.3.0

* Added `mkURIBs` for parsing `ByteString` as a `URI`.

## Modern URI 0.3.2.0

* Quasi-quoters from `Text.URI.QQ` now can be used in pattern context when
  the `ViewPatterns` extension is enabled.

* Dropped support for GHC 8.2.x.

## Modern URI 0.3.1.0

* Dropped support for GHC 8.0 and 7.10.

* Added Template Haskell `Lift` instance for the `URI` type and its
  sub-components.

## Modern URI 0.3.0.1

* Allow superfluous `&` right after question sign in query parameters.

## Modern URI 0.3.0.0

* Uses Megaparsec 7. Visible API changes amount to an adjustment in
  definition of the `ParseException` type.

## Modern URI 0.2.2.0

* Removed a potentially overlapping instance `Arbitrary (NonEmpty (RText
  'PathPiece))`.

* Fixed a bug that made it impossible to have empty host names. This allows
  us to parse URIs like `file:///etc/hosts`.

## Modern URI 0.2.1.0

* Added `emptyURI`—`URI` value representing the empty URI.

## Modern URI 0.2.0.0

* Changed the type of `uriPath` field of the `URI` record from `[RText
  'PathPiece]` to `Maybe (Bool, NonEmpty (RText 'PathPiece))`. This allows
  us to store whether there is a trailing slash in the path or not. See the
  updated documentation for more information.

* Added the `relativeTo` function.

* Added the `uriTrailingSlash` 0-1 traversal in `Text.URI.Lens`.

## Modern URI 0.1.2.1

* Allow Megaparsec 6.4.0.

## Modern URI 0.1.2.0

* Fixed handling of `+` in query strings. Now `+` is parsed as space and
  serialized as `%2b` as per RFC 1866 (paragraph 8.2.1). White space in
  query parameters is serialized as `+`.

## Modern URI 0.1.1.1

* Fixed implementation of `Text.URI.Lens.queryParam` traversal.

## Modern URI 0.1.1.0

* Derived `NFData` for `ParseException`.

* Adjusted percent-encoding in renders so it's only used when absolutely
  necessary. Previously we percent-escaped a bit too much, which, strictly
  speaking, did not make the renders incorrect, but that didn't look nice
  either.

## Modern URI 0.1.0.1

* Updated the readme to include “Quick start” instructions and some
  examples.

## Modern URI 0.1.0.0

* Changed the type of `uriAuthority` from `Maybe Authority` to `Either Bool
  Authority`. This allows to know if URI path is absolute or not without
  duplication of information, i.e. when the `Authority` component is present
  the path is necessarily absolute, otherwise the `Bool` value tells if it's
  absolute (`True`) or relative (`False`).

* Added `isPathAbsolute` in `Text.URI` and the corresponding getter in
  `Text.URI.Lens`.

## Modern URI 0.0.2.0

* Added the `renderStr` and `renderStr'` functions for efficient rendering
  to `String` and `ShowS`.

* Added the `parserBs` that can consume strict `ByteString` streams.

## Modern URI 0.0.1.0

* Initial release.
