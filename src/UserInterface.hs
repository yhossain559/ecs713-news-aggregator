{-# LANGUAGE OverloadedStrings #-}

module UserInterface
  ( renderNews, filterNews, renderArticleHtml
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

filterNews :: Text.Text -> Text.Text -> [NewsArticle] -> [NewsArticle]
filterNews keyword topic = filter matches
  where
    normalise = Text.toCaseFold . Text.strip
    matches article =
      (Text.null (normalise topic) || fmap normalise (category article) == Just (normalise topic))
      && any (Text.isInfixOf (normalise keyword) . normalise)
             [headline article, maybe "" id (summary article)]

renderArticleHtml :: NewsArticle -> Text.Text
renderArticleHtml article =
  "<article><h2>" <> escape (headline article) <> "</h2><p>"
  <> escape (source article) <> maybe "" ((" · " <>) . escape) (category article)
  <> "</p>" <> paragraph (publishedDate article) <> paragraph (summary article)
  <> link <> "</article>"
  where
    paragraph = maybe "" (\value -> "<p>" <> escape value <> "</p>")
    url = articleUrl article
    link
      | any (`Text.isPrefixOf` url) ["https://", "http://"] =
          "<a href=\"" <> escape url <> "\">Read original article</a>"
      | otherwise = ""
    escape = Text.concatMap encode
    encode '&' = "&amp;"
    encode '<' = "&lt;"
    encode '>' = "&gt;"
    encode '"' = "&quot;"
    encode '\'' = "&#39;"
    encode c = Text.singleton c
