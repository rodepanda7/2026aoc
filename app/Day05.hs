module Main (main) where
import Data.List.Extra (replace)
import qualified Data.Set as Set
import Numeric (showOct)

data Button = APP Int | MUL Int | DIV Int | REPL Int Int | OCT | BKSP deriving (Eq, Show)

pressButton :: Int -> Button -> Int
pressButton digits (APP n) = n + 10 * digits
pressButton digits (MUL n) = n * digits
pressButton digits (DIV n) = div digits n -- if n = 0, we let the program crash
pressButton digits (REPL from to) = read $ replace (show from) (show to) $ show digits
pressButton digits OCT = read $ showOct digits ""
pressButton digits BKSP = div digits 10

pressButtonLimit :: Int -> Button -> Int
pressButtonLimit digits b = if pressButton digits b < 10000 then pressButton digits b else digits

possibleNumbers :: [Button] -> Int -> Int -> Set.Set Int
possibleNumbers buttons initial depth =
    go depth (Set.singleton initial) (Set.singleton initial)
  where
    go 0 _ visited = visited
    go remaining frontier visited =
        let next = Set.fromList [ pressButtonLimit n button | n <- Set.toList frontier, button <- buttons]
            newNumbers = next `Set.difference` visited in

        if newNumbers == Set.empty
            then visited
            else go (remaining - 1) newNumbers (Set.union visited newNumbers)

parseButton :: String -> Button
parseButton [] = error "Empty button"
parseButton [_] = error "Invalid button"
parseButton (_:rest) = case init rest of
    "oct" -> OCT
    "bksp" -> BKSP
    ('*':n) -> MUL (read n)
    ('/':n) -> DIV (read n)
    (from:'-':'>':to) -> REPL (read [from]) (read to)
    n -> APP (read n)

buttons :: String -> Int
buttons content = sum $ possibleNumbers ((map parseButton) $ words content) 0 3

buttons2 :: String -> Int
buttons2 content = sum $ possibleNumbers ((map parseButton) $ words content) 0 1000

main :: IO ()
main = do
    content <- readFile "input/day05.txt"
    putStrLn $ show $ buttons content
    putStrLn $ show $ buttons2 content