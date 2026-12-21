{-# LANGUAGE OverloadedStrings #-}

module NewsCollector
  ( collectNews, parseRSS, fetchNews, collectFeeds, ukFeeds
  ) where

import Control.Exception (try)
import qualified Data.ByteString.Lazy as BL
import Data.Either (partitionEithers)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client
  ( HttpException, httpLbs, newManager, parseUrlThrow, responseBody )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Timeout (timeout)
import Text.XML (def, parseLBS)
import Text.XML.Cursor (Cursor, content, element, fromDocument, ($/), ($//))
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

type Feed = (Text, String)

ukFeeds :: [Feed]
ukFeeds =
  [ ("BBC News", "https://feeds.bbci.co.uk/news/uk/rss.xml")
  , ("The Guardian", "https://www.theguardian.com/uk-news/rss")
  ]

parseRSS :: Text -> BL.ByteString -> Either Text [NewsArticle]
parseRSS publisher bytes = do
  doc <- either (const (Left "Malformed XML")) Right (parseLBS def bytes)
  let channels = fromDocument doc $/ element "channel"
      articles = mapMaybe readItem (concatMap (\c -> c $/ element "item") channels)
  case articles of
    [] -> Left "No usable RSS items"
    _ -> Right articles
  where
    readItem :: Cursor -> Maybe NewsArticle
    readItem item = do
      let field name = do
            node <- listToMaybe (item $/ element name)
            let value = T.strip (T.concat (node $// content))
            if T.null value then Nothing else Just value
      title <- field "title"
      url <- field "link"
      if any (`T.isPrefixOf` url) ["https://", "http://"]
        then Just (NewsArticle Nothing title publisher (field "pubDate") url
                    (field "description") (field "category"))
        else Nothing

-- Keep successful feeds even when another publisher is unavailable.
collectFeeds :: (String -> IO (Either Text BL.ByteString)) -> [Feed]
             -> IO ([NewsArticle], [Text])
collectFeeds download feeds = do
  results <- mapM collect feeds
  let (warnings, batches) = partitionEithers results
  pure (concat batches, warnings)
  where
    collect (publisher, url) = do
      result <- download url
      pure $ case result >>= parseRSS publisher of
        Left reason -> Left (publisher <> ": " <> reason)
        Right articles -> Right articles

fetchNews :: IO ([NewsArticle], [Text])
fetchNews = do
  manager <- newManager tlsManagerSettings
  let download url = do
        result <- timeout 10000000 $ try $ do
          request <- parseUrlThrow url
          responseBody <$> httpLbs request manager
        pure $ case result of
          Nothing -> Left "Request timed out"
          Just (Left err) -> Left (T.pack (show (err :: HttpException)))
          Just (Right body) -> Right body
  collectFeeds download ukFeeds
