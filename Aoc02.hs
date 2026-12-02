module Aoc02 (aoc02p1, aoc02p2) where

import Data.Map qualified as M
import Data.Map (Map, (!))
import Data.List
import Data.List.NonEmpty qualified as NE
import Data.Maybe

road :: String
road = "roygbv"

roadSteps :: [String]
roadSteps = [a : pure b | a <- road, b <- road]

distances :: Map String Int
distances = M.fromList $ zip roadSteps $ concat $ snd $
    foldr (\_ (i, a) ->
              (succ i, take len (drop i $ concat $ replicate 2 indices) : a)
          ) (0, []) indices
    where indices = [1 .. len]
          len = length road

steps :: String -> [String]
steps path = zipWith (\a -> (a :) . pure) path $ drop 1 path

distance :: String -> Int
distance = foldr (\v -> ((distances ! v) +)) 0 . steps

firstStep :: String -> Int
firstStep = (distances !) . (startRoad :) . take 1
    where startRoad = maybe undefined fst $ uncons road

aoc02p1:: String -> Int
aoc02p1 = (+) <$> distance <*> firstStep

longestSteps :: String
longestSteps = maybe undefined (\(h, t) -> h : reverse t) $ uncons road

sortPath :: String -> Map Char String
sortPath = M.fromList . map ((,) <$> NE.head <*> NE.toList) . NE.group . sort

longestPath :: String -> [Char]
longestPath path =
    foldr (\v -> let vs = fromMaybe "" $ M.lookup v $ sortPath path
                 in (vs ++)
          ) [] longestSteps

aoc02p2:: String -> Int
aoc02p2 = ((+) <$> distance <*> firstStep) . longestPath

