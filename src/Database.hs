{-# LANGUAGE OverloadedStrings #-}

module Database
  ( withDatabase
  , initialiseDatabase
  , insertNews
  , allNews
  , findNewsById
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Database.SQLite.Simple
  ( Connection, Only (..), execute, execute_, query, query_, withConnection )
import News (NewsArticle (..))

withDatabase :: FilePath -> (Connection -> IO a) -> IO a
withDatabase path action = withConnection path $ \db -> do
  initialiseDatabase db
  action db

initialiseDatabase :: Connection -> IO ()
initialiseDatabase db =
  execute_ db
    "CREATE TABLE IF NOT EXISTS articles (\
    \id INTEGER PRIMARY KEY, headline TEXT NOT NULL, source TEXT NOT NULL, \
    \published_date TEXT, url TEXT NOT NULL UNIQUE, summary TEXT, category TEXT)"

-- SQLite assigns local IDs. A repeated feed URL keeps its original row.
insertNews :: Connection -> NewsArticle -> IO ()
insertNews db article =
  execute db
    "INSERT INTO articles (headline, source, published_date, url, summary, category) \
    \VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT(url) DO NOTHING"
    ( headline article, source article, publishedDate article
    , articleUrl article, summary article, category article
    )

fromRow :: (Int, Text, Text, Maybe Text, Text, Maybe Text, Maybe Text) -> NewsArticle
fromRow (identifier, title, publisher, date, url, body, topic) =
  NewsArticle (Just identifier) title publisher date url body topic

allNews :: Connection -> IO [NewsArticle]
allNews db =
  map fromRow <$> query_ db
    "SELECT id, headline, source, published_date, url, summary, category FROM articles ORDER BY id"

findNewsById :: Connection -> Int -> IO (Maybe NewsArticle)
findNewsById db identifier =
  listToMaybe . map fromRow <$> query db
    "SELECT id, headline, source, published_date, url, summary, category FROM articles WHERE id = ?"
    (Only identifier)
