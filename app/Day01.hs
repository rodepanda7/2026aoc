module Main (main) where

import Data.List (sortOn)
import Data.Ord (Down(..))
import qualified Data.MultiSet as Mset

getProd :: [(Int, Int)] -> Int
getProd = product . map fst

getTop3 :: [Int] -> [(Int, Int)]
getTop3 ns = take 3 $ sortOn (Down . snd) (Mset.toOccurList $ Mset.fromList ns)

getLowest3 :: [Int] -> [(Int, Int)]
getLowest3 ns = take 3 $ sortOn snd (Mset.toOccurList $ Mset.fromList ns)

toIntList :: String -> [Int]
toIntList = map read . words

main :: IO ()
main = do
    contents <- readFile "input/day01.txt"
    let solution1 = (show . getProd . getTop3. toIntList) contents
    let solution2 = (show . getProd . getLowest3 . toIntList) contents
    putStrLn $ "Solution 1: " ++ solution1
    putStrLn $ "Solution 2: " ++ solution2