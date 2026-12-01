module Main where

import Control.Monad
import System.Environment

import Aoc01

main :: IO ()
main = do
    args <- getArgs
    when (null args || "1" `elem` args) $ do
        input <- map read . lines <$> readFile "input01.txt"
        putStrLn ">>> Day 1"
        print $ aoc01p1 input
        print $ aoc01p2 input

