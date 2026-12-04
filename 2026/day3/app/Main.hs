{-# LANGUAGE BlockArguments #-}

module Main (main) where

import Control.Arrow ((&&&))
import Control.Monad (guard)
import Data.List ((\\))
import Data.Set (Set)
import Data.Set qualified as Set

type Row = Int
type Col = Int

type Coord = (Row, Col)

type Input = Set Coord

part1 :: Input -> Int
part1 trees = snd . foldl foldFn ([], 0) $ rows trees
 where
  foldFn (potentials, squares) row =
    let
      newPotentialsForThisRow = potentialsForRowNoRotation row trees
      potentialsInThisRow = filter (all (\(r, _) -> r == row)) potentials
      squaresInThisRow = length $ filter (all (`Set.member` trees)) potentialsInThisRow
      stillApplicablePotentials = potentials \\ potentialsInThisRow
     in
      (stillApplicablePotentials ++ newPotentialsForThisRow, squares + squaresInThisRow)

type PotentialSquare = [Coord]

potentialsForRowNoRotation :: Row -> Input -> [PotentialSquare]
potentialsForRowNoRotation row trees =
  do
    tree1 <- treesInRow row trees
    tree2 <- treesInRow row trees
    guard (tree2 > tree1 && tree1 /= tree2)
    let spacing = tree2 - tree1
    pure [(row + spacing, tree1), (row + spacing, tree2)]

-- squaresWithRotation :: Input -> Int
squaresWithRotation :: Input -> Int
squaresWithRotation trees =
  let treeList = Set.toList trees
   in ((`div` 4) . sum) $ do
        tree1@(row1, col1) <- treeList
        tree2@(row2, col2) <- treeList
        -- Rotate, and make sure the resulting tree is in the set
        let (vRow1, vCol1) = (col2 - col1, -(row2 - row1))
        let tree3@(row3, col3) = (row2 + vRow1, col2 + vCol1)
        -- Rotate again, doing the same check
        let (vRow2, vCol2) = (vCol1, -vRow1)
        let tree4@(row4, col4) = (row3 + vRow2, col3 + vCol2)
        let (vRow3, vCol3) = (vCol2, -vRow2)
        -- If after all rotations we've come back to the original, it's a square
        let isSquare = (row4 + vRow3 == row1) && (col4 + vCol3 == col1)
        guard (tree1 /= tree2 && Set.member tree3 trees && Set.member tree4 trees && isSquare)
        pure 1

part2 :: Input -> Int
part2 = squaresWithRotation

parseInput :: String -> Input
parseInput input =
  Set.fromList $
    do
      (rowIdx, row) <- zip [0 ..] (lines input)
      (colIdx, col) <- zip [0 ..] row
      guard (col /= '.')
      pure (rowIdx, colIdx)

rows :: Input -> [Row]
rows = Set.toList . Set.map fst

treesInRow :: Row -> Input -> [Col]
treesInRow row = Set.toList . Set.map snd . Set.filter (\(r, _) -> r == row)

main :: IO ()
main = do
  sample <- readFile "sample.txt"
  input <- readFile "input.txt"

  print $ (part1 &&& part2) $ parseInput sample
  print $ (part1 &&& part2) $ parseInput input
