module NewsCollector
  ( collectNews
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import News (NewsArticle (..))

-- Keep the first article for each known ID; articles without IDs are retained.
collectNews :: [NewsArticle] -> [NewsArticle]
collectNews = go Set.empty
  where
    go :: Set Int -> [NewsArticle] -> [NewsArticle]
    go _ [] = []
    go seen (article : rest) =
      case articleId article of
        Nothing -> article : go seen rest
        Just identifier
          | Set.member identifier seen -> go seen rest
          | otherwise -> article : go (Set.insert identifier seen) rest
