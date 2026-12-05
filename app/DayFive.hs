module DayFive where

import Control.Monad
import Data.Char
import qualified Data.IntSet as IS
import Data.List
import Numeric

data Button
    = Append Int
    | Multiply Int
    | Divide Int
    | Replace Int Int
    | Octal
    | Backspace
    | Noop
    deriving (Show)

parseButton :: String -> Button
parseButton ('[' : a : "]") = Append (digitToInt a)
parseButton ('[' : '*' : a : "]") = Multiply (digitToInt a)
parseButton ('[' : '/' : a : "]") = Divide (digitToInt a)
parseButton ('[' : a : '-' : '>' : b : "]") = Replace (digitToInt a) (digitToInt b)
parseButton "[oct]" = Octal
parseButton "[bksp]" = Backspace
parseButton _ = error "Invalid button"

pressButton :: Button -> Int -> Int
pressButton (Append a) = (+ a) . (10 *)
pressButton (Multiply a) = (* a)
pressButton (Divide a) = (`div` a)
pressButton (Replace a b) =
    read
        . map (\c -> if c == intToDigit a then intToDigit b else c)
        . show
pressButton Octal = read . (`showOct` "")
pressButton Backspace = (`div` 10)
pressButton Noop = id

readInput :: IO [Button]
readInput = do
    contents <- readFile "inputs/DayFive.txt"
    pure $ parseButton <$> words contents

partOne :: [Button] -> Int
partOne buttons =
    sum . nub $
        [foldr ((.) . pressButton) id presses 0 | presses <- replicateM 3 buttons']
  where
    buttons' = Noop : buttons

partTwo :: [Button] -> Int
partTwo buttons = IS.foldl' (+) 0 $ bfs IS.empty (IS.singleton 0)
  where
    bfs visited frontier
        | IS.null frontier = visited
        | otherwise = bfs visited' frontier'
      where
        visited' = IS.union visited frontier
        frontier' =
            IS.fromList
                [ y
                | x <- IS.toList frontier
                , button <- buttons
                , let y = pressButton button x
                , y < 10000
                ]
                IS.\\ visited'

dayFive :: IO ()
dayFive = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
