module Main (main) where
import Data.List (sortOn)
import Data.Ord (Down(..))
data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Enum, Show, Eq)

toColor :: Char -> Color
toColor 'r' = Red
toColor 'o' = Orange
toColor 'y' = Yellow
toColor 'g' = Green
toColor 'b' = Blue
toColor 'v' = Violet
toColor _ = error "Invalid color"

distance :: Color -> Color -> Int
distance c1 c2 = if   (fromEnum c1 < fromEnum c2)
                 then (fromEnum c2 - fromEnum c1)
                 else (fromEnum c2 + 6 - fromEnum c1)

getDistance :: Color -> [Color] -> Int
getDistance _ [] = 0
getDistance color (c:cs) = (distance color c) + getDistance c cs

colorList :: String -> [Color]
colorList input = map toColor input

result1 :: String -> Int
result1 = (getDistance Red) . colorList

result2 :: String -> Int
result2 = getDistance Red . sortOn (\c -> Down(if c == Red then 6 else fromEnum c)) . colorList

main :: IO ()
main = do
    content <- readFile "input/day02.txt"
    putStrLn $ show $ result1 content
    putStrLn $ show $ result2 content