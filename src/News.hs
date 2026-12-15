module News
  ( NewsItem (..)
  ) where

data NewsItem = NewsItem
  { newsId :: String
  , title :: String
  , source :: String
  , url :: String
  , summary :: String
  , publishedAt :: String
  , tags :: [String]
  }
  deriving (Eq, Show, Read)
