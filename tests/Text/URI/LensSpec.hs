{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Text.URI.LensSpec (spec) where

import Data.Bifunctor (first)
import Data.Functor.Const
import Data.Functor.Identity
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, maybeToList)
import Data.Monoid (First (..))
import Data.Profunctor (Choice)
import Data.Tagged
import Test.Hspec
import Test.QuickCheck

import Text.URI (QueryParam (..), RText, RTextLabel (..), URI (..))
import Text.URI qualified as URI
import Text.URI.Lens qualified as L

spec :: Spec
spec = do
  describe "uriScheme" $ lensLaws L.uriScheme
  describe "uriAuthority" $ lensLaws L.uriAuthority
  describe "uriPath" $ do
    it "gets what it sets" $
      property $ \uri xs ->
        view L.uriPath (set L.uriPath xs uri) `shouldBe` xs
    it "sets what it gets" $
      property $ \uri ->
        set L.uriPath (view L.uriPath uri) uri `shouldBe` uri
    it "sets twice as it sets once, unless it removes the path first" $
      property $ \uri x xs ys ->
        set L.uriPath ys (set L.uriPath (x : xs) uri)
          `shouldBe` set L.uriPath ys uri
    it "forgets the trailing slash when it removes the path" $
      property $ \uri x ->
        uriPath (set L.uriPath [x] (set L.uriPath [] uri))
          `shouldBe` Just (False, x :| [])
    it "keeps the trailing slash" $
      property $ \uri x ->
        isJust (uriPath uri) ==>
          fmap fst (uriPath (set L.uriPath [x] uri))
            `shouldBe` fmap fst (uriPath uri)
    it "adds a path without a trailing slash" $
      property $ \uri x ->
        uriPath (set L.uriPath [x] uri{uriPath = Nothing})
          `shouldBe` Just (False, x :| [])
    it "removes the path when given no pieces" $
      property $ \uri ->
        uriPath (set L.uriPath [] uri) `shouldBe` Nothing
  describe "isPathAbsolute" $
    it "tells if the path is absolute" $
      property $ \uri ->
        view L.isPathAbsolute uri `shouldBe` URI.isPathAbsolute uri
  describe "uriTrailingSlash" $ do
    it "targets the trailing slash of the path" $
      property $ \uri ->
        toListOf L.uriTrailingSlash uri
          `shouldBe` fmap fst (maybeToList (uriPath uri))
    it "sets the trailing slash of the path" $
      property $ \uri x ->
        uriPath (set L.uriTrailingSlash x uri)
          `shouldBe` fmap (first (const x)) (uriPath uri)
  describe "uriQuery" $ lensLaws L.uriQuery
  describe "uriFragment" $ lensLaws L.uriFragment
  describe "authUserInfo" $ lensLaws L.authUserInfo
  describe "authHost" $ lensLaws L.authHost
  describe "authPort" $ lensLaws L.authPort
  describe "uiUsername" $ lensLaws L.uiUsername
  describe "uiPassword" $ lensLaws L.uiPassword
  describe "_QueryFlag" $ do
    prismLaws L._QueryFlag
    it "does not match a parameter" $
      property $ \k v ->
        preview L._QueryFlag (QueryParam k v) `shouldBe` Nothing
  describe "_QueryParam" $ do
    prismLaws L._QueryParam
    it "does not match a flag" $
      property $ \k ->
        preview L._QueryParam (QueryFlag k) `shouldBe` Nothing
  describe "queryFlag" $ do
    it "finds a flag among parameters" $
      property $ \k qs qs' ->
        view (L.queryFlag k) (qs <> [QueryFlag k] <> qs') `shouldBe` True
    it "tells if there is a flag with the key" $
      property $ \k qs ->
        view (L.queryFlag k) qs `shouldBe` QueryFlag k `elem` qs
    it "ignores parameters with the key" $
      property $ \k v ->
        view (L.queryFlag k) [QueryParam k v] `shouldBe` False
  describe "queryParam" $ do
    it "targets the values of every parameter with the key" $
      property $ \k v v' qs ->
        let qs' = [QueryParam k v, QueryFlag k] <> qs <> [QueryParam k v']
         in toListOf (L.queryParam k) qs'
              `shouldBe` [x | QueryParam k' x <- qs', k' == k]
    it "modifies the values of every parameter with the key" $
      property $ \k v qs ->
        let qs' = [QueryParam k v] <> qs <> [QueryParam k v]
            modified (QueryParam k' _) | k' == k = QueryParam k' v
            modified q = q
         in set (L.queryParam k) v qs' `shouldBe` fmap modified qs'
  describe "unRText" $
    it "projects the text" $
      property $ \(x :: RText 'PathPiece) ->
        view L.unRText x `shouldBe` URI.unRText x

----------------------------------------------------------------------------
-- Helpers

type Lens' s a = forall f. Functor f => (a -> f a) -> s -> f s

type Prism' s a =
  forall p f. (Choice p, Applicative f) => p a (f a) -> p s (f s)

-- | Check the laws of a lens.
lensLaws ::
  (Arbitrary s, Show s, Eq s, Arbitrary a, Show a, Eq a) =>
  Lens' s a ->
  Spec
lensLaws l = do
  it "gets what it sets" $
    property $ \s x ->
      view l (set l x s) `shouldBe` x
  it "sets what it gets" $
    property $ \s ->
      set l (view l s) s `shouldBe` s
  it "sets twice as it sets once" $
    property $ \s x y ->
      set l y (set l x s) `shouldBe` set l y s

-- | Check the laws of a prism.
prismLaws ::
  (Arbitrary s, Show s, Eq s, Arbitrary a, Show a, Eq a) =>
  Prism' s a ->
  Spec
prismLaws p = do
  it "previews what it reviews" $
    property $ \x ->
      preview p (review p x) `shouldBe` Just x
  it "reviews what it previews" $
    property $ \s ->
      fmap (review p) (preview p s) `shouldBe` (s <$ preview p s)

-- | Get the target of a lens or a getter.
view :: ((a -> Const a a) -> s -> Const a s) -> s -> a
view l = getConst . l Const

-- | Set the targets of a lens, a traversal, or a prism.
set :: ((a -> Identity a) -> s -> Identity s) -> a -> s -> s
set l x = runIdentity . l (const (Identity x))

-- | Collect the targets of a traversal.
toListOf :: ((a -> Const [a] a) -> s -> Const [a] s) -> s -> [a]
toListOf l = getConst . l (\x -> Const [x])

-- | Get the target of a prism, if it matches.
preview ::
  ((a -> Const (First a) a) -> s -> Const (First a) s) ->
  s ->
  Maybe a
preview p = getFirst . getConst . p (Const . First . Just)

-- | Build a value with a prism.
review :: (Tagged a (Identity a) -> Tagged s (Identity s)) -> a -> s
review p = runIdentity . unTagged . p . Tagged . Identity
