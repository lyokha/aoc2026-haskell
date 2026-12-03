module Aoc03 (aoc03p1, aoc03p2) where

import Data.List
import Data.Function
import Data.Set qualified as S

indices :: [String] -> [[Int]]
indices = map $ foldr (\(i, v) a ->
                          if v == '#' then i : a else a
                      ) [] . zip [0 :: Int ..]

aoc03p1 :: [String] -> Int
aoc03p1 = sum . map squares
        . filter ((> 1) . length) . groupBy ((==) `on` snd) . sortOn snd
        . concatMap (\(i, a) -> map (i, ) $ perms a) . zip [0 :: Int ..]
        . indices
    where perms row = [(a, b) | a <- row, b <- row, b > a]
          squares rows = length [() | (y1, (x1, x2)) <- rows, (y2, _) <- rows
                                    , y2 - y1 == x2 - x1
                                ]

aoc03p2 :: [String] -> Int
aoc03p2 rows =
    let allPoints = concatMap (\(i, a) -> map (i, ) a)
                  $ zip [0 :: Int ..] $ indices rows
        allPairs = pairs allPoints
        allPoints' = S.fromList allPoints
    in aoc03p1 rows +
        foldr (\((x1, y1), (x2, y2)) a ->
                   let dx = x2 - x1
                       dy = y2 - y1
                       p1 =  (x1 - dy, y1 + dx)
                       p2 =  (x2 - dy, y2 + dx)
                   in if validAltPoint p1 && validAltPoint p2 &&
                         p1 `S.member` allPoints' && p2 `S.member` allPoints'
                          then a + 1 else a
              ) 0 allPairs
    where pairs ps = [(a, b) | a@(x1, y1) <- ps, b@(x2, y2) <- ps
                             , x2 > x1, y2 > y1
                     ]
          validAltPoint (x, y) = x >= 0 && y < depth
          depth = length rows

