module Main (main) where

import Clustering (clusterByTag)
import Database (allNews, emptyDatabase, findNewsById, insertNews)
import News (NewsItem (..))
import NewsCollector (collectNews)
import SampleData (sampleNews)

main :: IO ()
main = do
  assert "collector removes duplicate IDs and keeps the first item"
    (collectNews (sampleNews ++ sampleNews) == sampleNews)
  assert "database can insert and find an item"
    (findNewsById "sample-1" (insertNews (head sampleNews) emptyDatabase) == Just (head sampleNews))
  assert "database insertion keeps IDs unique"
    (length (allNews (insertNews (head sampleNews) (insertNews (head sampleNews) emptyDatabase))) == 1)
  assert "clustering groups items by their first tag"
    (length (clusterByTag sampleNews) == 2)

assert :: String -> Bool -> IO ()
assert description condition =
  if condition
    then pure ()
    else fail ("Test failed: " ++ description)
