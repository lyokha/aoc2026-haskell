module Aoc06 (aoc06Grid, aoc06p1, aoc06p2) where

import Control.Monad (join)
import Data.List
import Data.HashMap.Strict qualified as HM
import Data.HashMap.Strict (HashMap, (!))
import Data.HashSet qualified as HS
import Data.Bifunctor
import Data.Function
import Data.Maybe
import Data.Char

toIntList :: String -> (Int, [Int])
toIntList = bimap read (map read) . fromJust . uncons
          . filter (maybe False (isDigit . fst) . uncons)
          . groupBy ((&&) `on` isDigit)

type Grid = (HashMap Int [Int], [(Int, [Int])])

aoc06Grid :: [String] -> Grid
aoc06Grid = ((,) <$> id <*> corners)
          . HM.fromList . map groupByNeghbours
          . groupBy ((==) `on` fst) . sortOn fst
          . concatMap (perms . toIntList)
    where perms (v, vs) = concat [[(v, a), (a, v)] | a <- vs]
          groupByNeghbours ((v, n) : vs) = (v, n : map snd vs)
          groupByNeghbours _ = undefined
          corners = foldr (\v@(_, ns) a ->
                               if length ns == 2 then v : a else a
                          ) [] . HM.toList

aoc06p1 :: Grid -> Int
aoc06p1 (vs, corners) =
    case corners of
        (v1, [p1, p1']) : (v2, [p2, p2']) : _ ->
            step (p1, p1', v1) (p2, p2', v2)
        _ -> undefined
    where step (p1, p1', v1) (p2, p2', v2)
              | v1 == v2 = v1
              | otherwise =
                  let n1 = case (vs ! p1) `intersect` (vs ! p1') \\ pure v1 of
                               [v] -> v
                               _ -> undefined
                      n2 = case (vs ! p2) `intersect` (vs ! p2') \\ pure v2 of
                               [v] -> v
                               _ -> undefined
                      ps1 = vs ! n1 \\ [p1, p1']
                      ps2 = vs ! n2 \\ [p2, p2']
                  in case ps1 of
                         [pn1, pn1'] ->
                             case ps2 of
                                 [pn2, pn2'] ->
                                     step (pn1, pn1', n1) (pn2, pn2', n2)
                                 _ -> undefined
                         _ -> undefined

aoc06p2 :: Grid -> (Int, Int)
aoc06p2 (vs, corners) =
    let coords v1 v2 = snd $ snd $ maybe undefined fst $ uncons $
            dropWhile ((lenVsOfInterest > ) . length . snd . snd) $
                scanl (\a@(v, (sl, cs)) i ->
                           let x = i `mod` sideLen
                               y = i `div` sideLen
                               x' = if even y then x else sideLen - x
                           in if length cs >= lenVsOfInterest
                                  then a
                                  else let vn = nextVertex sl
                                              $ map ((,) <$> (vs !) <*> id)
                                              $ deleteVisited sl $ vs ! v
                                           sln = HS.insert vn sl
                                       in  (vn
                                           ,(sln, if vn `elem` vsOfInterest
                                                      then (vn, (x', y)) : cs
                                                      else cs
                                            )
                                           )
                      ) (v2, (HS.fromList [v1, v2], start)) [2 :: Int ..]
            where start = (if v1 `elem` vsOfInterest
                               then pure (v1, (0, 0))
                               else []) ++
                          if v2 `elem` vsOfInterest
                              then pure (v2, (1, 0))
                              else []
        nextVertex sl = snd .
            minimumBy (\(v1, _) (v2, _) ->
                           let vl1 = length $ deleteVisited sl v1
                               vl2 = length $ deleteVisited sl v2
                           in if vl1 == vl2
                                  then compare (length v2) (length v1)
                                  else compare vl1 vl2
                      )
        deleteVisited sl = HS.toList . ((`HS.difference` sl) . HS.fromList)
    in join bimap (round @Double
                  . ((/) <$> fromIntegral . sum <*> fromIntegral . length)
                  ) $ unzip $ map (affineTransCoords . uncurry coords) vss
    where sideLen = round @Double @Int $ sqrt $ fromIntegral $ length vs
          vss = foldr (\i a -> case drop i corners of
                                   (c1, c2 : c3 : _) : _ ->
                                       (c1, c2) : (c1, c3) : a
                                   _ -> undefined
                      ) [] [0 .. 3]
          vsOfInterest = [1, 2, 3, 2026]
          lenVsOfInterest = length vsOfInterest
          affineTransCoords cs = case sort cs of
              [(1, (x1, y1)), (2, (x2, y2)), (3, (x3, y3)), (2026, (x4, y4))]
                ->
                  let det = (x2 - x1) * (y3 - y1) - (y2 - y1) * (x3 - x1)
                      w1 = fromIntegral @Int @Double
                          ((x2 - x4) * (y3 - y4) - (y2 - y4) * (x3 - x4)) /
                              fromIntegral det
                      w2 = fromIntegral @Int @Double
                          ((x4 - x1) * (y3 - y1) - (y4 - y1) * (x3 - x1)) /
                              fromIntegral det
                      w3 = 1.0 - w1 - w2
                      x' = w1 * refX1 + w2 * refX2 + w3 * refX3
                      y' = w1 * refY1 + w2 * refY2 + w3 * refY3
                  in (round @Double @Int x', round @Double @Int y')
              _ -> undefined
          ((refX1, refY1), (refX2, refY2), (refX3, refY3)) =
              ((47, 30), (29, 59), (56, 35))

