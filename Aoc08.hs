module Aoc08 (aoc08p1) where

import Data.List

aoc08p1 :: String -> Int -> Int -> String
aoc08p1 seed start len =
    take len $ drop (start - 1) $ maybe undefined fst $
        uncons $ dropWhile (((start + len) >) . length) $
            scanl (\a i -> a ++ reverse (take i $ drop (i - 1) a))
                seed [1 :: Int ..]

-- part 2
-- a n =  last (a (n - 1)) : a (n - 2) ++ pure _
