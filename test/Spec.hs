{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clustering
  ( clusterArticles
  , defaultThreshold
  , jaccardSimilarity
  , normaliseHeadline
  )
import qualified Data.Set as Set
import Database (allNews, initialiseDatabase, withDatabase, findNewsById, insertNews)
import News (NewsArticle (..))
import NewsCollector (collectNews, collectFeeds, parseRSS, ukFeeds)
import Data.Either (isLeft)
import Data.List (sort)
import qualified Data.Text as T
import Evaluation (loadFixture, scores)
import UserInterface (filterNews, renderArticleHtml)
import Test.Hspec (describe, hspec, it, shouldBe, shouldReturn, shouldSatisfy)

main :: IO ()
main = hspec $ do
  describe "RSS collection" $ do
    let rss = "<rss><channel><item><title> A &amp; B </title><link>https://example.org/story</link>\
              \<description><![CDATA[News today]]></description><pubDate>Monday</pubDate>\
              \<category>UK</category></item><item><title>Missing link</title></item>\
              \<item><title> </title><link>https://example.org</link></item></channel></rss>"
        story = NewsArticle Nothing "A & B" "BBC News" (Just "Monday")
                  "https://example.org/story" (Just "News today") (Just "UK")
    it "decodes RSS fields and skips incomplete items" $
      parseRSS "BBC News" rss `shouldBe` Right [story]
    it "rejects broken XML and feeds without valid items" $ do
      parseRSS "BBC News" "<rss><channel>" `shouldSatisfy` isLeft
      parseRSS "BBC News" "<rss><channel/></rss>" `shouldSatisfy` isLeft
    it "preserves successful results and names failed feeds" $ do
      let download url = pure $ if "bbci" `T.isInfixOf` T.pack url then Right rss else Left "timeout"
      collectFeeds download ukFeeds `shouldReturn` ([story], ["The Guardian: timeout"])
    it "continues after a malformed first feed" $ do
      let download url = pure $ Right $ if "bbci" `T.isInfixOf` T.pack url then "<bad>" else rss
      collectFeeds download ukFeeds `shouldReturn`
        ([story {source = "The Guardian"}], ["BBC News: Malformed XML"])

  describe "labelled CSV" $ do
    it "forms seven groups from twelve stories" $ do
      articles <- map snd <$> loadFixture
      length articles `shouldBe` 12
      sort (map length (clusterArticles defaultThreshold articles)) `shouldBe` [1,1,1,2,2,2,3]
    it "counts true positives, false positives and missed pairs at each cutoff" $ do
      rows <- loadFixture
      [scores t rows | t <- [0.25, defaultThreshold, 0.75]]
        `shouldBe` [(6,3,0), (6,0,0), (1,0,5)]
    it "combines case-insensitive keyword and exact category filters" $ do
      articles <- map snd <$> loadFixture
      length (filterNews " RAIL " "" articles) `shouldBe` 4
      length (filterNews "" "sport" articles) `shouldBe` 2
      filterNews "rail" "Sport" articles `shouldBe` []
      filterNews "summary" "Science" [articleOne] `shouldBe` [articleOne]

  describe "article HTML" $ do
    it "escapes text and quoted link attributes" $ do
      let html = renderArticleHtml (articleOne {headline = "<script>&", summary = Just "it's",
                    articleUrl = "https://example.org/?a=1&b=\"x\""})
      html `shouldSatisfy` T.isInfixOf "&lt;script&gt;&amp;"
      html `shouldSatisfy` T.isInfixOf "it&#39;s"
      html `shouldSatisfy` T.isInfixOf "?a=1&amp;b=&quot;x&quot;"
    it "omits unsafe links" $
      renderArticleHtml (articleOne {articleUrl = "javascript:alert(1)"})
        `shouldSatisfy` (not . T.isInfixOf "href=")

  describe "collectNews" $ do
    it "keeps the first article for each known ID" $
      collectNews [articleOne, articleDuplicate]
        `shouldBe` [articleOne]
    it "preserves articles without IDs" $
      collectNews [articleWithoutId, articleWithoutId]
        `shouldBe` [articleWithoutId, articleWithoutId]

  describe "SQLite storage" $ do
    it "creates the schema automatically and preserves rows on reinitialisation" $
      withDatabase ":memory:" $ \db -> do
        insertNews db articleWithoutId
        initialiseDatabase db
        allNews db `shouldReturn` [articleOne]
        findNewsById db 1 `shouldReturn` Just articleOne
        findNewsById db 2 `shouldReturn` Nothing

    it "keeps the first record for a repeated URL even with a different ID" $
      withDatabase ":memory:" $ \db -> do
        insertNews db articleOne
        insertNews db (articleDuplicate {articleId = Just 90})
        allNews db `shouldReturn` [articleOne]

    it "stores distinct URLs and preserves missing optional fields" $
      withDatabase ":memory:" $ \db -> do
        let other = articleOne {articleUrl = "https://example.org/other",
                                publishedDate = Nothing, summary = Nothing, category = Nothing}
        insertNews db articleOne
        insertNews db other
        allNews db `shouldReturn` [articleOne, other {articleId = Just 2}]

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

    it "returns no groups for an empty input" $
      clusterArticles defaultThreshold [] `shouldBe` []

    it "joins disjoint headlines through a bridge and preserves input order" $ do
      let first = articleOne {headline = "rail strike"}
          lastStory = articleOne {headline = "pay talks"}
          bridge = articleOne {headline = "rail strike pay talks"}
          stories = [first, lastStory, bridge]
      clusterArticles 0.5 stories `shouldBe` [stories]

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
