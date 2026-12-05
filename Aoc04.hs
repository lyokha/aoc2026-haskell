module Aoc04 (aoc04) where

import Data.List
import Data.Function

cmp :: Char -> Char -> Ordering
cmp a b | a == '?' || b == '?' = EQ | otherwise = a `compare` b

cmps :: String -> String -> Ordering
cmps (x : xs) (y : ys) = case cmp x y of EQ -> cmps xs ys; v -> v
cmps _ _ = EQ

groups :: String -> [[String]]
groups s = map (filter (any (/= '?')) . map (map snd)) $
    foldr (\i -> (groupBy ((==) `on` (`div` i) . fst) (zip [0 ..] s) :))
        [] [1 .. length s]

shortest :: [[String]] -> Int
shortest = succ . length . takeWhile not . map allEq
    where allEq ss =
              let ss' = zip [0 :: Int ..] ss
              in all ((EQ ==) . uncurry cmps)
                     [(a, b) | (i, a) <- ss', (j, b) <- ss', j > i]

aoc04 :: [String] -> Int
aoc04 = sum . map (shortest . groups)

