module Main where

import Control.Monad
import System.Environment

import Aoc01
import Aoc02
import Aoc03
import Aoc04
import Aoc05
import Aoc06
import Aoc07

main :: IO ()
main = do
    args <- getArgs
    when (null args || "1" `elem` args) $ do
        input <- map read . lines <$> readFile "input01.txt"
        putStrLn ">>> Day 1"
        print $ aoc01p1 input
        print $ aoc01p2 input
    when (null args || "2" `elem` args) $ do
        input <- takeWhile (/= '\n') <$> readFile "input02.txt"
        putStrLn ">>> Day 2"
        print $ aoc02p1 input
        print $ aoc02p2 input
    when (null args || "3" `elem` args) $ do
        input <- lines <$> readFile "input03.txt"
        putStrLn ">>> Day 3"
        print $ aoc03p1 input
        print $ aoc03p2 input
    when (null args || "4" `elem` args) $ do
        input <- lines <$> readFile "input04.txt"
        putStrLn ">>> Day 4"
        print $ aoc04 input
        print $ aoc04 $ pure $ concat input
    when (null args || "5" `elem` args) $ do
        input <- words <$> readFile "input05.txt"
        putStrLn ">>> Day 5"
        let bs = map read input
        print $ aoc05p1 bs
        print $ aoc05p2 bs
    when (null args || "6" `elem` args) $ do
        input <- lines <$> readFile "input06.txt"
        putStrLn ">>> Day 6"
        let grid = aoc06Grid input
        print $ aoc06p1 grid
        print $ aoc06p2 grid
    when (null args || "7" `elem` args) $ do
        input <- lines <$> readFile "input07.txt"
        putStrLn ">>> Day 7"
        let tree = aoc07BuildTree input
        print tree
        let extTree = aoc07ExtendNodes tree
        print extTree
        print $ aoc07 tree "SHOVEL"
        print $ aoc07 extTree "X"

