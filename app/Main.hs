module Main (main) where

import SampleData (sampleNews)
import UserInterface (renderNews)

main :: IO ()
main = putStrLn (renderNews sampleNews)
