{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clustering
  ( clusterArticles
  , defaultThreshold
  , jaccardSimilarity
  , normaliseHeadline
  )
import qualified Data.Set as Set
import Database (allNews, emptyDatabase, findNewsById, insertNews)
import News (NewsArticle (..))
import NewsCollector (collectNews)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "collectNews" $ do
    it "keeps the first article for each known ID" $
      collectNews [articleOne, articleDuplicate]
        `shouldBe` [articleOne]
    it "preserves articles without IDs" $
      collectNews [articleWithoutId, articleWithoutId]
        `shouldBe` [articleWithoutId, articleWithoutId]

  describe "Database" $ do
    it "inserts and finds an article by ID" $ do
      let database = insertNews articleOne emptyDatabase
      findNewsById 1 database `shouldBe` Just articleOne
    it "keeps the most recently inserted article for an existing ID" $ do
      let database =
            insertNews articleDuplicate (insertNews articleOne emptyDatabase)
      allNews database `shouldBe` [articleDuplicate]

  describe "headline normalisation and clustering" $ do
    it "normalises case, punctuation, and common words" $
      normaliseHeadline "THE UK Government, announces NEW support!"
        `shouldBe` Set.fromList ["uk", "government", "announces", "support"]

    it "calculates Jaccard similarity from unique shared and total words" $ do
      let first = Set.fromList ["uk", "government", "announces", "economic", "support"]
          second = Set.fromList ["uk", "government", "announces", "financial", "support"]
      jaccardSimilarity first second `shouldBe` (4 / 6)

    it "returns zero when both headlines have no usable words" $
      jaccardSimilarity Set.empty Set.empty `shouldBe` 0

    it "uses a 0.45 default threshold" $
      defaultThreshold `shouldBe` 0.45

    it "groups related headlines regardless of their categories" $ do
      let relatedArticle =
            articleOne
              { headline = "Headline research advances"
              , category = Just "politics"
              }
          clusters = clusterArticles defaultThreshold [articleOne, relatedArticle]
      clusters `shouldBe` [[articleOne, relatedArticle]]

    it "honours the threshold and keeps unrelated headlines separate" $ do
      let first = articleOne {headline = "solar battery"}
          exactMatch = articleOne {headline = "solar battery grid storage"}
      map length (clusterArticles 0.5 [first, exactMatch]) `shouldBe` [2]
      map length (clusterArticles 0.51 [first, exactMatch]) `shouldBe` [1, 1]

    it "keeps empty headlines as separate singleton groups" $ do
      let first = articleOne {headline = "the and of"}
          second = articleOne {headline = "a the and"}
      map length (clusterArticles defaultThreshold [first, second])
        `shouldBe` [1, 1]

    it "returns singleton groups for an invalid threshold" $
      map length (clusterArticles 1.5 [articleOne, uncategorizedArticle])
        `shouldBe` [1, 1]

articleOne :: NewsArticle
articleOne =
  NewsArticle
    { articleId = Just 1
    , headline = "A research headline"
    , source = "Example News"
    , publishedDate = Just "2025-01-15"
    , articleUrl = "https://example.com/article"
    , summary = Just "An example summary."
    , category = Just "science"
    }

articleDuplicate :: NewsArticle
articleDuplicate = articleOne {headline = "Updated headline"}

articleWithoutId :: NewsArticle
articleWithoutId = articleOne {articleId = Nothing}

uncategorizedArticle :: NewsArticle
uncategorizedArticle = articleOne {category = Nothing}
