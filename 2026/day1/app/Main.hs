module Main (main) where

import Control.Arrow ((&&&))
import Data.List (group, sort, sortOn)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Ord qualified

type Id = Integer
type Input = [Id]

type Frequency = Integer

parseInput :: String -> Input
parseInput = fmap read . lines

-- constructMap :: Input -> Map Frequency [Id]
-- constructMap = _Toido . group . sort

part1 :: Input -> Integer
part1 = product . fmap (product . take 1) . take 3 . sortOn (Data.Ord.Down . length) . group . sort

part2 :: Input -> Integer
part2 = product . fmap (product . take 1) . take 3 . sortOn length . group . sort

main :: IO ()
main = do
  sampleInput <- parseInput <$> readFile "sample.txt"
  input <- parseInput <$> readFile "input.txt"

  putStrLn "Sample:"
  print $ part1 &&& part2 $ sampleInput

  putStrLn "Input:"
  print $ part1 &&& part2 $ input
