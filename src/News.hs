module News
  ( NewsArticle (..)
  ) where

import Data.Text (Text)

data NewsArticle = NewsArticle
  { articleId :: Maybe Int
  , headline :: Text
  , source :: Text
  , publishedDate :: Maybe Text
  , articleUrl :: Text
  , summary :: Maybe Text
  , category :: Maybe Text
  }
  deriving (Eq, Show)
