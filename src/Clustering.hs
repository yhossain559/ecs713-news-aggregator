{-# LANGUAGE OverloadedStrings #-}

module Clustering
  ( defaultThreshold
  , normaliseHeadline
  , jaccardSimilarity
  , clusterArticles
  ) where

import Data.Char (isAlphaNum, toLower)
import Data.List (partition)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import News (NewsArticle (..))

defaultThreshold :: Double
defaultThreshold = 0.45

stopWords :: Set Text
stopWords =
  Set.fromList
    [ "a", "an", "and", "are", "as", "at", "be", "been", "before"
    , "by", "for", "from", "had", "has", "have", "he", "her", "his"
    , "in", "into", "is", "it", "its", "of", "on", "or", "said"
    , "says", "she", "that", "the", "their", "them", "this", "to"
    , "was", "were", "what", "when", "where", "which", "who", "will"
    , "with", "after", "over", "under", "new"
    ]

normaliseHeadline :: Text -> Set Text
normaliseHeadline =
  Set.fromList . filter isUsefulWord . Text.words . cleanText
  where
    cleanText = Text.pack . map replacePunctuation . map toLower . Text.unpack
    replacePunctuation character
      | isAlphaNum character = character
      | otherwise = ' '
    isUsefulWord word =
      Text.length word > 1 && word `Set.notMember` stopWords

jaccardSimilarity :: Set Text -> Set Text -> Double
jaccardSimilarity left right
  | Set.null union = 0
  | otherwise = fromIntegral (Set.size intersection) / fromIntegral (Set.size union)
  where
    intersection = Set.intersection left right
    union = Set.union left right

clusterArticles :: Double -> [NewsArticle] -> [[NewsArticle]]
clusterArticles threshold articles
  | not (threshold >= 0 && threshold <= 1) = map (: []) articles
  | otherwise = buildComponents (zip [0 ..] articles)
  where
    buildComponents [] = []
    buildComponents (firstArticle : remainingArticles) =
      let firstIndex = fst firstArticle
          (componentIndices, unclustered) =
            grow [firstArticle] (Set.singleton firstIndex) remainingArticles
          component =
            [ article
            | (index, article) <- firstArticle : remainingArticles
            , index `Set.member` componentIndices
            ]
       in component : buildComponents unclustered

    grow [] componentIndices remaining =
      (componentIndices, remaining)
    grow (current : frontier) componentIndices remaining =
      let (neighbours, nonNeighbours) =
            partition (isRelated (snd current)) remaining
          discoveredIndices = Set.fromList (map fst neighbours)
       in grow
            (frontier ++ neighbours)
            (Set.union componentIndices discoveredIndices)
            nonNeighbours

    isRelated firstArticle secondArticle =
      let firstWords = normaliseHeadline (headline firstArticle)
          secondWords = normaliseHeadline (headline secondArticle)
       in not (Set.null firstWords || Set.null secondWords)
            && jaccardSimilarity firstWords secondWords >= threshold
