{-# LANGUAGE OverloadedStrings #-}

module Clustering
  ( clusterByTag
  ) where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import News (NewsArticle, category)

clusterByTag :: [NewsArticle] -> Map Text [NewsArticle]
clusterByTag = foldl' addItem Map.empty
  where
    addItem clusters article =
      let tag = maybe "Uncategorized" id (category article)
       in Map.insertWith (flip (++)) tag [article] clusters
