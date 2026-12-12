module Aoc11 (aoc11BuildInstPipe, aoc11BuildFuncs, aoc11p1, aoc11p2) where

import Text.Parsec hiding (uncons)
import Data.List
import Data.List.NonEmpty qualified as NE

type I = Integer

data Inst = Plus I | Minus I | PlusIfGreaterThan I I | PlusIfLessThan I I
          | MinusIfGreaterThan I I | MinusIfLessThan I I

aoc11BuildInstPipe :: [String] -> [Inst]
aoc11BuildInstPipe = map (either undefined id . parse instParser "inst")
    where instParser = choice
              [ try $ toPlusInst <$> (accIs *> accPlus) <*> cond
              ,       toMinusInst <$> (accIs *> minusAcc) <*> cond
              ]
          toPlusInst n c = case c of
                               Nothing -> Plus n
                               Just (GT, l) -> PlusIfGreaterThan l n
                               Just (LT, l) -> PlusIfLessThan l n
                               _ -> undefined
          toMinusInst n c = case c of
                                Nothing -> Minus n
                                Just (GT, l) -> MinusIfGreaterThan l n
                                Just (LT, l) -> MinusIfLessThan l n
                                _ -> undefined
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
aoc11BuildFuncs (Plus v) = ((v +), [always $ subtract v])
aoc11BuildFuncs (Minus v) = ((v -), [always (v -)])
aoc11BuildFuncs (PlusIfGreaterThan l v) =
    (\acc -> if acc > l then v + acc else acc, [(subtract v, (> l)), always id])
aoc11BuildFuncs (PlusIfLessThan l v) =
    (\acc -> if acc < l then v + acc else acc, [(subtract v, (< l)), always id])
aoc11BuildFuncs (MinusIfGreaterThan l v) =
    (\acc -> if acc > l then v - acc else acc, [((v -), (> l)), always id])
aoc11BuildFuncs (MinusIfLessThan l v) =
    (\acc -> if acc < l then v - acc else acc, [((v -), (< l)), always id])

always :: (I -> I) -> (I -> I, I -> Bool)
always = (, const True)

aoc11TraceBack :: [[(I -> I, I -> Bool)]] -> I -> [I]
aoc11TraceBack [[(f, _)]] acc = [f acc]
aoc11TraceBack [[(f1, p1), (f2, p2)]] acc =
    let (v1, v2) = (f1 acc, f2 acc)
        (v1', v2') = ([v1 | p1 v1], [v2 | p2 v2])
    in v1' ++ v2'
aoc11TraceBack ([(f, _)] : fs) acc = aoc11TraceBack fs (f acc)
aoc11TraceBack ([(f1, p1), (f2, p2)] : fs) acc =
    let (v1, v2) = (f1 acc, f2 acc)
        (v1', v2') = ([v1 | p1 v1], [v2 | p2 v2])
        t1 = if null v1' then [] else aoc11TraceBack fs v1
        t2 = if null v2' then [] else aoc11TraceBack fs v2
    in t1 ++ t2
aoc11TraceBack _ _ = undefined

aoc11p1 :: I -> [I -> I] -> I
aoc11p1 = foldl $ flip ($)

aoc11p2 :: I -> [[(I -> I, I -> Bool)]] -> [I]
aoc11p2 = ((map NE.head . NE.group . sort) .) . flip aoc11TraceBack

