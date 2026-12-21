{-# LANGUAGE OverloadedStrings #-}

module Evaluation (loadFixture, scores) where

import Clustering (clusterArticles)
import Data.List (tails)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import News (NewsArticle (..))

-- This controlled fixture has three unquoted, comma-free fields per row.
loadFixture :: IO [(Text, NewsArticle)]
loadFixture = do
  rows <- T.lines <$> TIO.readFile "data/labelled-stories.csv"
  case rows of
    "story,category,headline" : body -> mapM readStory (zip [1..] body)
    _ -> fail "Unexpected labelled fixture header"
  where
    readStory (i, row) = case T.splitOn "," row of
      [label, topic, title] | all (not . T.null) [label, topic, title] ->
        pure (label, NewsArticle (Just i) title publisher Nothing url Nothing (Just topic))
      _ -> fail ("Invalid fixture row " ++ show i)
      where
        publisher = ["Example A", "Example B", "Example C"] !! ((i - 1) `mod` 3)
        url = "https://example.org/" <> T.pack (show i)

-- Compare all unordered pairs, including those connected through a bridge.
scores :: Double -> [(Text, NewsArticle)] -> (Int, Int, Int)
scores cutoff rows =
  ( Set.size (Set.intersection expected actual)
  , Set.size (Set.difference actual expected)
  , Set.size (Set.difference expected actual)
  )
  where
    pairs xs = [(a,b) | a:rest <- tails xs, b <- rest]
    key a b = (min (articleId a) (articleId b), max (articleId a) (articleId b))
    expected = Set.fromList [key a b | ((x,a),(y,b)) <- pairs rows, x == y]
    actual = Set.fromList [key a b | group <- clusterArticles cutoff (map snd rows),
                                    (a,b) <- pairs group]
