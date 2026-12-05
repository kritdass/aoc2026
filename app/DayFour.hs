module DayFour where

import Data.List hiding ((!?))
import Data.Maybe
import Data.Vector (Vector, (!?))
import qualified Data.Vector as V

data Color
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    | Any
    deriving (Eq)
type Barcode = Vector Color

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
    pure $ V.fromList . map parseColor <$> lines contents

leastInstructions :: Barcode -> Int
leastInstructions barcode =
    fromMaybe 0 $
        find
            leastInstructions'
            [1 .. len]
  where
    len = V.length barcode
    offsetValid' i color n k
        | j >= len = True
        | color == Any = offsetValid' (i + 1) color' n k
        | color == color' || color' == Any = offsetValid' (i + 1) color n k
        | otherwise = False
      where
        j = n * i + k
        color' = fromMaybe Any $ barcode !? j
    offsetValid n k = offsetValid' 0 (fromMaybe Any $ barcode !? k) n k
    leastInstructions' n = all (offsetValid n) [0 .. n - 1]

partOne :: [Barcode] -> Int
partOne = sum . map leastInstructions

partTwo :: [Barcode] -> Int
partTwo = leastInstructions . V.concat

dayFour :: IO ()
dayFour = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
