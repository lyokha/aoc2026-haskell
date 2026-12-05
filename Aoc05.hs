module Aoc05 (aoc05p1, aoc05p2) where

import Text.Read
import Text.Read.Lex (numberToInteger)
import Control.Applicative ((<|>))
import Data.List
import Data.List.NonEmpty qualified as NE
import Data.Char
import Data.Maybe
import Numeric (showOct)
import Data.HashSet qualified as HS
import Data.HashSet (HashSet)

type I = Int

data Button = Digit I | Mul I | Div I | Repl I I | Oct | Bksp

instance Read Button where
    readPrec = parens (parseDigit <|> parseMul <|> parseDiv <|> parseRepl <|>
                       parseOct <|> parseBksp)
        where parseDigit = do
                  Punc "[" <- lexP
                  Number v <- step readPrec
                  Punc "]" <- lexP
                  return $ Digit $ toDigit v
              parseMul = do
                  Punc "[" <- lexP
                  Symbol "*" <- lexP
                  Number v <- step readPrec
                  Punc "]" <- lexP
                  return $ Mul $ toDigit v
              parseDiv = do
                  Punc "[" <- lexP
                  Symbol "/" <- lexP
                  Number v <- step readPrec
                  Punc "]" <- lexP
                  return $ Div $ toDigit v
              parseRepl = do
                  Punc "[" <- lexP
                  Number vi <- step readPrec
                  Punc "->" <- lexP
                  Number vo <- step readPrec
                  Punc "]" <- lexP
                  return $ Repl (toDigit vi) $ toDigit vo
              parseOct = do
                  Punc "[" <- lexP
                  Ident "oct" <- lexP
                  Punc "]" <- lexP
                  return Oct
              parseBksp = do
                  Punc "[" <- lexP
                  Ident "bksp" <- lexP
                  Punc "]" <- lexP
                  return Bksp
              toDigit = fromIntegral . fromMaybe undefined . numberToInteger

apply :: Button -> I -> I
apply (Digit n) 0 = n
apply (Digit n) v = read $ show v ++ show n
apply (Mul n) v = v * n
apply (Div n) v = v `div` n
apply (Repl ni no) v = read $
    map (\c -> let d = digitToInt c
               in if d == ni then maybe undefined fst $ uncons $ show no else c
        ) $ show v
apply Oct v = read $ showOct v ""
apply Bksp v =
    let sv = show v
    in case sv of [_] -> 0; cs -> read $ maybe undefined fst $ unsnoc cs

aoc05p1 :: [Button] -> Int
aoc05p1 bs =
    let bss = [[a, b, c] | a <- bs, b <- bs, c <- bs]
    in sum $ map NE.head $ NE.group $ sort $ map (foldl (flip apply) 0) bss

apply' :: Button -> I -> I
apply' b v = let v' = apply b v in if v' < 10000 then v' else v

applyRec :: HashSet I -> HashSet I -> [Button] -> HashSet I
applyRec s ac bs =
    let s' = foldr (\v -> HS.union $ HS.fromList $ map (`apply'` v) bs)
                 HS.empty s
        s'' = HS.difference s' ac
        ac' = HS.union s' ac
    in if HS.null s'' then ac' else applyRec s'' ac' bs

aoc05p2 :: [Button] -> I
aoc05p2 = sum . applyRec (HS.singleton 0) HS.empty

