module DayFour where

import Data.List
import Data.Maybe

data Color
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    | Any
    deriving (Eq)
type Barcode = [Color]
type Instructions = [Color]

parseColor :: Char -> Color
parseColor 'r' = Red
parseColor 'o' = Orange
parseColor 'y' = Yellow
parseColor 'g' = Green
parseColor 'b' = Blue
parseColor 'v' = Violet
parseColor '?' = Any
parseColor _ = error "Unknown character"

readInput :: IO [Barcode]
readInput = do
    contents <- readFile "inputs/DayFour.txt"
    pure $ map parseColor <$> lines contents

testInstructions :: Barcode -> Instructions -> Bool
testInstructions (Any : xs) (y : ys) = testInstructions xs (ys ++ [y])
testInstructions (x : xs) (Any : ys) = testInstructions (x : xs) (x : ys)
testInstructions [] _ = True
testInstructions _ [] = error "Empty instructions"
testInstructions (x : xs) (y : ys)
    | x == y = testInstructions xs (ys ++ [y])
    | otherwise = False

leastInstructions :: Barcode -> Int
leastInstructions barcode =
    fromMaybe 0 $
        length <$> find (testInstructions barcode) (drop 1 . inits $ barcode)

partOne :: [Barcode] -> Int
partOne = sum . map leastInstructions

partTwo :: [Barcode] -> Int
partTwo = leastInstructions . concat

dayFour :: IO ()
dayFour = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
