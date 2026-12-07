{-# LANGUAGE LambdaCase #-}

module Aoc07 (aoc07BuildTree, aoc07ExtendNodes, aoc07) where

import Text.Parsec hiding (uncons)
import Data.HashMap.Strict qualified as HM
import Data.HashMap.Strict (HashMap)
import Data.HashSet qualified as HS
import Data.HashSet (HashSet)
import Data.List
import Data.List.NonEmpty qualified as NE
import Data.Maybe
import Data.Function
import Data.Bifunctor
import Control.Monad (join)
import Debug.Trace

type F = Double

data Node = At F F | From String F F | Between String String
          | Extends String String deriving (Show, Eq, Ord)

buildHashMap :: [(String, Node)] -> HashMap String [Node]
buildHashMap = HM.fromList
             . map ((,) <$> (fst . NE.head) <*> sort . map snd . NE.toList)
             . NE.groupBy ((==) `on` fst) . sort

aoc07BuildTree :: [String] -> HashMap String [Node]
aoc07BuildTree = buildHashMap
               . map (either undefined id . parse nodeParser "node")
    where nodeParser = choice
              [ try $ toNode1 <$> node <* isAt <*> coord
              , try $ toNode2 <$> node <* isBetween <*> node <* and' <*> node
              ,       toNode3 <$> node <* is <*> coord <* from <*> node
              ]
          toNode1 name (n1, n2) = (name, At n1 n2)
          toNode2 name = ((name, ) .) . Between
          toNode3 name (n1, n2) n = (name, From n n1 n2)
          node = many1 upper
          coord = (,) <$> number <* char ',' <*> number
          number = sign <*> (read <$> many1 digit)
          sign = option id $ negate <$ char '-' <|> id <$ char '+'
          is = space *> string "is" *> space
          isAt = is *> string "at" *> space
          isBetween = is *> string "between" *> space
          and' = space *> string "and" *> space
          from = space *> string "from" *> space

findNode :: Int -> HashSet String -> HashMap String [Node] -> String -> Maybe (F, F)
findNode i visited nodes name = trace (">>> " ++ replicate i ' ' ++ "Name " ++ name) $
    if name `HS.member` visited
        then Nothing
        else let visited' = HS.insert name visited
             in HM.lookup name nodes >>= \v -> trace ("Nodes: " ++ show v) (listToMaybe $
                    mapMaybe (\case
                                  At x y -> Just (x, y)
                                  From node1 x y -> do
                                      (x1, y1) <- findNode (i + 1) visited' nodes node1
                                      Just (x + x1, y + y1)
                                  Between node1 node2 -> do
                                      (x1, y1) <- findNode (i + 1) visited' nodes node1
                                      (x2, y2) <- findNode (i + 1) visited' nodes node2
                                      Just ((x1 + x2) / 2, (y1 + y2) / 2)
                                  Extends node1 node2 -> do
                                      (x1, y1) <- findNode (i + 1) visited' nodes node1
                                      (x2, y2) <- findNode (i + 1) visited' nodes node2
                                      Just (x1 + x2 + x2, y1 + y2 + y2)
                             ) v)

aoc07ExtendNodes :: HashMap String [Node] -> HashMap String [Node]
aoc07ExtendNodes = uncurry (HM.unionWith (++))
                 . ((,) <$> buildHashMap . concatMap extendNodes . HM.toList
                        <*> id
                   )
    where extendNodes (node, nodes) =
              foldr (\v a -> case v of
                                 From node1 x y ->
                                     (node1
                                     ,From node (negate x) (negate y)
                                     ) : a
                                 Between node1 node2 ->
                                     (node1, Extends node2 node) :
                                     (node2, Extends node1 node) : a
                                 _ -> a
                    ) [] nodes

aoc07 :: HashMap String [Node] -> String -> Maybe (Int, Int)
aoc07 = (fmap (join bimap (round @Double @Int)) .) . findNode 0 HS.empty

