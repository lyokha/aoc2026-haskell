{-# LANGUAGE LambdaCase #-}

module Aoc02 (aoc02p1) where

import Data.Map qualified as M
import Data.Map (Map, (!))
import Data.List (uncons)

road :: String
road = "roygbv"

roadSteps :: [String]
roadSteps = [a : pure b | a <- road, b <- road]

distances :: Map String Int
distances = M.fromList $ zip roadSteps $ concat $ snd $
    foldr (\_ (i, a) ->
              (succ i, take 6 (drop i $ concat $ replicate 2 indices) : a)
          ) (0, []) indices
    where indices = [1 .. length road]

steps :: String -> [String]
steps path = zipWith (\a -> (a :) . pure) path $ drop 1 path

fstStep :: Char -> Int
fstStep = \case 'r' -> 0; v -> distances ! ('r' : pure v)

distance :: String -> Int
distance = foldr (\v -> ((distances ! v) +)) 0 . steps

aoc02p1:: String -> Int
aoc02p1 = (+) <$> distance <*> fstStep . maybe undefined fst . uncons

