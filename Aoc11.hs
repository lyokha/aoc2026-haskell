module Aoc11 (aoc11BuildInstPipe, aoc11BuildFuncs, aoc11p1, aoc11p2) where

import Text.Parsec hiding (uncons)
import Data.List
import Data.HashMap.Strict qualified as HM
import Data.HashMap.Strict (HashMap)
import Data.STRef
import Control.Monad.ST

type I = Integer

data Inst = Plus I | Minus I | PlusIfGreaterThan I I | PlusIfLessThan I I
          | MinusIfGreaterThan I I | MinusIfLessThan I I

aoc11BuildInstPipe :: [String] -> [Inst]
aoc11BuildInstPipe = map (either undefined id . parse instParser "inst")
    where instParser = choice
              [ try $ toPlusInst <$> (accIs *> accPlus) <*> cond
              ,       toMinusInst <$> (accIs *> minusAcc) <*> cond
              ]
          toPlusInst n Nothing = Plus n
          toPlusInst n (Just (GT, l)) = PlusIfGreaterThan l n
          toPlusInst n (Just (LT, l)) = PlusIfLessThan l n
          toPlusInst _ _ = undefined
          toMinusInst n Nothing = Minus n
          toMinusInst n (Just (GT, l)) = MinusIfGreaterThan l n
          toMinusInst n (Just (LT, l)) = MinusIfLessThan l n
          toMinusInst _ _ = undefined
          accIs = string "acc" *> space *> char '=' *> space
          accPlus = string "acc" *> space *> char '+' *> space *> number
          minusAcc = number <* space <* char '-' <* space <* string "acc"
          number = sign <*> (read <$> many1 digit)
          sign = option id $ negate <$ char '-' <|> id <$ char '+'
          ifAcc = space *> string "if" *> space *> string "acc" *> space
          cond = option Nothing $ ifAcc *> choice
                     [ Just . (GT, ) <$> (char '>' *> space *> number)
                     , Just . (LT, ) <$> (char '<' *> space *> number)
                     ]

aoc11BuildFuncs :: Inst -> (I -> I, [(I -> I, I -> Bool)])
aoc11BuildFuncs (Plus v) = ((v +), [(subtract v, const True)])
aoc11BuildFuncs (Minus v) = ((v -), [((v -), const True)])
aoc11BuildFuncs (PlusIfGreaterThan l v) =
    ( \acc -> if acc > l then v + acc else acc
    , [(subtract v, (> l)), (id, (<= l))]
    )
aoc11BuildFuncs (PlusIfLessThan l v) =
    ( \acc -> if acc < l then v + acc else acc
    , [(subtract v, (< l)), (id, (>= l))]
    )
aoc11BuildFuncs (MinusIfGreaterThan l v) =
    (\acc -> if acc > l then v - acc else acc, [((v -), (> l)), (id, (<= l))])
aoc11BuildFuncs (MinusIfLessThan l v) =
    (\acc -> if acc < l then v - acc else acc, [((v -), (< l)), (id, (>= l))])

aoc11TraceBack :: Int -> STRef s (HashMap (Int, Int, I) [I])
               -> STRef s (HashMap (Int, I, I) [I])
               -> [[(I -> I, I -> Bool)]] -> I -> ST s [I]
aoc11TraceBack i memoI _ [[(f, _)]] acc = do
    let v = f acc
    mI <- readSTRef memoI
    maybe (do
              let vs = [v]
              modifySTRef' memoI $ HM.insert (i, 0, v) vs
              return vs
          ) return $ HM.lookup (i, 0, v) mI
aoc11TraceBack i memoI memo [[(f1, p1), (f2, p2)]] acc = do
    let (v1, v2) = (f1 acc, f2 acc)
        (v1', v2') = ([v1 | p1 v1], [v2 | p2 v2])
    m <- readSTRef memo
    maybe (do
               mI <- readSTRef memoI
               t1 <- maybe (do
                               let vs = v1'
                               modifySTRef' memoI $ HM.insert (i, 0, v1) vs
                               return vs
                           ) return $ HM.lookup (i, 0, v1) mI
               t2 <- maybe (do
                               let vs = v2'
                               modifySTRef' memoI $ HM.insert (i, 1, v2) vs
                               return vs
                           ) return $ HM.lookup (i, 1, v2) mI
               let vs = t1 ++ t2
               modifySTRef' memo $ HM.insert (i, v1, v2) vs
               return vs
          ) return $ HM.lookup (i, v1, v2) m
aoc11TraceBack i memoI memo ([(f, _)] : fs) acc = do
    let v = f acc
    mI <- readSTRef memoI
    maybe (do
              vs <- aoc11TraceBack (succ i) memoI memo fs v
              modifySTRef' memoI $ HM.insert (i, 0, v) vs
              return vs
          ) return $ HM.lookup (i, 0, v) mI
aoc11TraceBack i memoI memo ([(f1, p1), (f2, p2)] : fs) acc = do
    let (v1, v2) = (f1 acc, f2 acc)
        (v1', v2') = ([v1 | p1 v1], [v2 | p2 v2])
    m <- readSTRef memo
    maybe (do
               let j = succ i
               mI <- readSTRef memoI
               t1 <- maybe (do
                               vs <- if null v1'
                                         then return []
                                         else aoc11TraceBack j memoI memo fs v1
                               modifySTRef' memoI $ HM.insert (i, 0, v1) vs
                               return vs
                           ) return $ HM.lookup (i, 0, v1) mI
               t2 <- maybe (do
                               vs <- if null v2'
                                         then return []
                                         else aoc11TraceBack j memoI memo fs v2
                               modifySTRef' memoI $ HM.insert (i, 1, v2) vs
                               return vs
                           ) return $ HM.lookup (i, 1, v2) mI
               let vs = t1 ++ t2
               modifySTRef' memo $ HM.insert (i, v1, v2) vs
               return vs
          ) return $ HM.lookup (i, v1, v2) m
aoc11TraceBack _ _ _ _ _ = undefined

aoc11p1 :: I -> [I -> I] -> I
aoc11p1 = foldl $ flip ($)

aoc11p2 :: I -> [[(I -> I, I -> Bool)]] -> [I]
aoc11p2 start fs = sort $ runST $ do
    memoI <- newSTRef HM.empty
    memo <- newSTRef HM.empty
    aoc11TraceBack 0 memoI memo fs start

