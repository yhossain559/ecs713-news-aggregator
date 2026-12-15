{-# LANGUAGE OverloadedStrings #-}

module SampleData
  ( sampleNews
  ) where

import News (NewsArticle (..))

sampleNews :: [NewsArticle]
sampleNews =
  [ NewsArticle
      { articleId = Just 1
      , headline = "Cities expand urban tree-planting programs"
      , source = "Example News"
      , publishedDate = Just "2025-01-15"
      , articleUrl = "https://example.com/news/urban-trees"
      , summary = Just "Several cities announced new plans to increase urban tree cover."
      , category = Just "environment"
      }
  , NewsArticle
      { articleId = Just 2
      , headline = "Researchers publish an update on renewable energy storage"
      , source = "Example Science"
      , publishedDate = Just "2025-01-16"
      , articleUrl = "https://example.com/news/energy-storage"
      , summary = Just "A research team reported progress on long-duration energy storage."
      , category = Just "energy"
      }
  ]
