module Main (main) where

import Data.List (find)
import qualified Data.IntMap.Strict as IM

validPeriod :: String -> Int -> Bool
validPeriod barcode k =
    case foldl' check (Just IM.empty) (zip [0..] barcode) of
        Just _  -> True
        Nothing -> False
  where
    check Nothing _ = Nothing

    check (Just colors) (i, '?') =
        Just colors

    check (Just colors) (i, color) =
        let position = i `mod` k
        in case IM.lookup position colors of
            Nothing ->
                Just (IM.insert position color colors)

            Just previous
                | previous == color -> Just colors
                | otherwise         -> Nothing

minimumInstructions :: String -> Int
minimumInstructions barcode =
    case find (validPeriod barcode) [1 .. length barcode] of
        Just k  -> k
        Nothing -> error "No valid period found"

main :: IO ()
main = do
    input <- readFile "input/input.txt"

    let barcodes = (lines input)
        answer = sum (map minimumInstructions barcodes)
    let barcode = concat barcodes
        answer2 = minimumInstructions barcode
    print answer
    print answer2