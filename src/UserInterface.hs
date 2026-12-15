module UserInterface
  ( renderNews
  ) where

import News (NewsItem (..))

renderNews :: [NewsItem] -> String
renderNews [] = "No news available."
renderNews items = unlines (concatMap renderItem items)
  where
    renderItem item =
      [ title item
      , "  Source: " ++ source item
      , "  Published: " ++ publishedAt item
      , "  " ++ summary item
      , "  " ++ url item
      , ""
      ]
