{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Main (main) where

import Control.Monad.Trans.Writer (Writer, runWriter, tell)
import Data.Foldable (find, foldlM, foldrM, traverse_)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (nub)

pairUp :: [a] -> [(a, a)]
pairUp [] = []
pairUp (a : b : rest) = (a, b) : pairUp rest
pairUp [_] = []

part1 :: String -> Writer [String] Int
part1 input = do
  let paired = pairUp (lines input)
  let Just (startingIndex, _) = find (\(_, c) -> c == 'S') $ zip [0 ..] $ fst $ head paired
  tell ["Starting at: " <> show startingIndex]
  fst
    <$> foldlM
      foldFn
      (1, [startingIndex])
      (drop 1 paired)
 where
  foldFn :: (Int, [Int]) -> (String, String) -> Writer [String] (Int, [Int])
  foldFn (totalSplits, entryPoints) (splitterLine, _) = do
    let splitterIndices = fmap fst $ filter (\(idx, c) -> idx `elem` entryPoints && c == '^') $ zip [0 ..] splitterLine
        outputIndices = nub $ splitterIndices >>= \idx -> [idx - 1, idx + 1]
    tell ["Ray coming in at: " <> show entryPoints, "Splitter Line: " <> show (zip [0 ..] splitterLine), "Splitter indices: " <> show splitterIndices]
    pure (totalSplits + (length outputIndices), outputIndices)

main :: IO ()
main = do
  sample <- readFile "sample.txt"
  let (val, log) = runWriter (part1 sample)
  traverse_ putStrLn log
  print val