module Main (main) where

import Control.Arrow ((&&&))
import Data.List (find, sortBy, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Ord (Down (..))

type Input = String

waypoints :: [Char]
waypoints = "roygbv" ++ "roygbv"

distances :: Char -> [(Char, Int)]
distances c = sortOn (Down . snd) $ (\w -> (w, distance c w)) <$> take 6 (dropWhile (/= c) waypoints)

distance :: (Num t) => Char -> Char -> t
distance from to =
  go 0 (drop 1 $ dropWhile (/= from) waypoints)
 where
  go accum [] = accum
  go accum (x : xs)
    | x == to = accum + 1
    | otherwise = go (accum + 1) xs

parseInput :: String -> Input
parseInput = id

part1 :: Input -> Integer
part1 = go (0, 'r')
 where
  go :: (Integer, Char) -> [Char] -> Integer
  go (accum, _) [] = accum
  go (accum, prev) [x] = accum + distance prev x
  go (accum, prev) (x : xs) = go (accum + distance prev x, x) xs

part2 :: Input -> Integer
part2 = go 'r'
 where
  go _ "" = 0
  go waypoint remaining =
    let (toCompute, rest) = reSort waypoint remaining
     in distance waypoint toCompute + go toCompute rest

breakAll :: Char -> [Char] -> [([Char], [Char])]
breakAll waypoint remainingInput = (\(c, _) -> break (== c) remainingInput) <$> distances waypoint

reSort :: Char -> [Char] -> (Char, String)
reSort waypoint remainingInput = maybe (' ', "") (\(f, rest) -> (head rest, f ++ drop 1 rest)) (find (\(_, cs) -> not (null cs)) $ breakAll waypoint remainingInput)

main :: IO ()
main = do
  sample <- readFile "sample.txt"
  input <- readFile "input.txt"

  print $ (part1 &&& part2) $ parseInput sample

  print $ (part1 &&& part2) $ parseInput input