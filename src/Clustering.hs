module Clustering
  ( clusterByTag
  ) where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import News (NewsItem, tags)

clusterByTag :: [NewsItem] -> Map String [NewsItem]
clusterByTag = foldl' addItem Map.empty
  where
    addItem clusters item =
      let tag = case tags item of
            firstTag : _ -> firstTag
            [] -> "Uncategorized"
       in Map.insertWith (flip (++)) tag [item] clusters
