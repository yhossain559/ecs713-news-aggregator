module UserInterface
  ( renderNews
  ) where

import qualified Data.Text as Text
import News (NewsArticle (..))

renderNews :: [NewsArticle] -> String
renderNews [] = "No news available."
renderNews articles = unlines (concatMap renderArticle articles)
  where
    renderArticle article =
      [ Text.unpack (headline article)
      , "  Source: " ++ Text.unpack (source article)
      , "  Published: " ++ maybe "Unknown" Text.unpack (publishedDate article)
      , "  " ++ maybe "No summary available." Text.unpack (summary article)
      , "  " ++ Text.unpack (articleUrl article)
      , ""
      ]
