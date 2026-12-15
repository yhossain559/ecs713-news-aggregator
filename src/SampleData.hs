module SampleData
  ( sampleNews
  ) where

import News (NewsItem (..))

sampleNews :: [NewsItem]
sampleNews =
  [ NewsItem
      { newsId = "sample-1"
      , title = "Cities expand urban tree-planting programs"
      , source = "Example News"
      , url = "https://example.com/news/urban-trees"
      , summary = "Several cities announced new plans to increase urban tree cover."
      , publishedAt = "2025-01-15"
      , tags = ["environment", "cities"]
      }
  , NewsItem
      { newsId = "sample-2"
      , title = "Researchers publish an update on renewable energy storage"
      , source = "Example Science"
      , url = "https://example.com/news/energy-storage"
      , summary = "A research team reported progress on long-duration energy storage."
      , publishedAt = "2025-01-16"
      , tags = ["energy", "research"]
      }
  ]
