{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clustering (clusterByTag)
import qualified Data.Map.Strict as Map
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

  describe "clusterByTag" $ do
    it "groups articles by category and uses Uncategorized when absent" $ do
      let clusters = clusterByTag [articleOne, uncategorizedArticle]
      Map.lookup "science" clusters `shouldBe` Just [articleOne]
      Map.lookup "Uncategorized" clusters `shouldBe` Just [uncategorizedArticle]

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
