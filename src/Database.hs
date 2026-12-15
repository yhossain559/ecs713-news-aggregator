module Database
  ( NewsDatabase
  , emptyDatabase
  , insertNews
  , allNews
  , findNewsById
  ) where

import News (NewsArticle, articleId)
import NewsCollector (collectNews)

newtype NewsDatabase = NewsDatabase [NewsArticle]
  deriving (Eq, Show)

emptyDatabase :: NewsDatabase
emptyDatabase = NewsDatabase []

insertNews :: NewsArticle -> NewsDatabase -> NewsDatabase
insertNews article (NewsDatabase articles) =
  NewsDatabase (collectNews (article : articles))

allNews :: NewsDatabase -> [NewsArticle]
allNews (NewsDatabase articles) = articles

findNewsById :: Int -> NewsDatabase -> Maybe NewsArticle
findNewsById identifier (NewsDatabase articles) =
  findFirst ((== Just identifier) . articleId) articles
  where
    findFirst _ [] = Nothing
    findFirst predicate (article : rest)
      | predicate article = Just article
      | otherwise = findFirst predicate rest
