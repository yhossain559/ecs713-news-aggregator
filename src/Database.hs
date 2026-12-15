module Database
  ( NewsDatabase
  , emptyDatabase
  , insertNews
  , allNews
  , findNewsById
  ) where

import News (NewsItem, newsId)
import NewsCollector (collectNews)

newtype NewsDatabase = NewsDatabase [NewsItem]
  deriving (Eq, Show)

emptyDatabase :: NewsDatabase
emptyDatabase = NewsDatabase []

insertNews :: NewsItem -> NewsDatabase -> NewsDatabase
insertNews item (NewsDatabase items) =
  NewsDatabase (collectNews (item : items))

allNews :: NewsDatabase -> [NewsItem]
allNews (NewsDatabase items) = items

findNewsById :: String -> NewsDatabase -> Maybe NewsItem
findNewsById identifier (NewsDatabase items) =
  findFirst ((== identifier) . newsId) items
  where
    findFirst _ [] = Nothing
    findFirst predicate (item : rest)
      | predicate item = Just item
      | otherwise = findFirst predicate rest
