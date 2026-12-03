module Main (main) where

import qualified Data.Set as Set
import Data.Set (Set)

parseTrees :: String -> Set (Int, Int)
parseTrees input =
  Set.fromList
    [ (r, c)
    | (r, line) <- zip [0 ..] (lines input)
    , (c, ch)   <- zip [0 ..] line
    , ch == '#'
    ]

otherPoints :: (Int, Int) -> (Int, Int) -> (Int, Int, Int, Int)
otherPoints (r1, c1) (r2, c2) = let (dr, dc) = (r2 - r1, c2 - c1) in
    (r1 + dc, c1 - dr, r2 + dc, c2 - dr)

countSquares :: String -> Int
countSquares input = length
  [ ()
  | (r1, c1) <- Set.toList trees
  , (r2, c2) <- Set.toList trees
  , (r1, c1) /= (r2, c2)
  , let (r1', c1', r2', c2') = otherPoints (r1, c1) (r2, c2)
  , Set.member (r1', c1') trees
  , Set.member (r2', c2') trees
  ] `div` 4
  where
    trees = parseTrees input

main :: IO ()
main = do
  input <- readFile "input/day03.txt"
  print (countSquares input)