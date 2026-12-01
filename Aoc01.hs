module Aoc01 (aoc01p1, aoc01p2) where

import Data.List
import Data.List.NonEmpty qualified as NE
import Data.Ord

aoc01 :: ([(Int, Int)] -> [(Int, Int)]) -> [Int] -> Int
aoc01 sortByLength = product . take 3 . map fst
                   . sortByLength . map ((,) <$> NE.head <*> length)
                   . NE.group . sort

aoc01p1 :: [Int] -> Int
aoc01p1 = aoc01 $ sortOn $ Down . snd

aoc01p2 :: [Int] -> Int
aoc01p2 = aoc01 $ sortOn snd

