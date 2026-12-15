module NewsCollector
  ( collectNews
  ) where

import News (NewsItem, newsId)

-- Keep the first item for each ID, preserving the original order.
collectNews :: [NewsItem] -> [NewsItem]
collectNews = go []
  where
    go _ [] = []
    go seen (item : rest)
      | item `hasIdIn` seen = go seen rest
      | otherwise = item : go (item : seen) rest

    hasIdIn item = any ((== newsId item) . newsId)
