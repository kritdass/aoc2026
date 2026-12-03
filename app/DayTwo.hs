module DayTwo where

import Data.Char
import Data.IntMultiSet (IntMultiSet)
import qualified Data.IntMultiSet as IMS
import Data.List

colorToCoord :: Char -> Int
colorToCoord 'r' = 0
colorToCoord 'o' = 1
colorToCoord 'y' = 2
colorToCoord 'g' = 3
colorToCoord 'b' = 4
colorToCoord 'v' = 5
colorToCoord c = error ("Unexpected character: " ++ show c)

readInput :: IO [Int]
readInput = do
    contents <- readFile "inputs/DayTwo.txt"
    pure $ colorToCoord <$> dropWhileEnd isSpace contents

distance :: Int -> Int -> Int
distance instruction state = (instruction - state - 1) `mod` 6 + 1

partOne' :: Int -> Int -> [Int] -> Int
partOne' accum state (instruction : program) = partOne' accum' instruction program
  where
    accum' = accum + distance instruction state
partOne' accum _ [] = accum

partOne :: [Int] -> Int
partOne = partOne' 0 0

partTwo' :: Int -> Int -> IntMultiSet -> Int
partTwo' accum state counts
    | IMS.null counts = accum
    | otherwise = case find (`IMS.member` counts) candidates of
        Nothing -> accum
        Just next -> partTwo' (accum + distance next state) next (IMS.delete next counts)
  where
    candidates = [(state + dist) `mod` 6 | dist <- [6, 5 .. 1]]

partTwo :: [Int] -> Int
partTwo = partTwo' 0 0 . IMS.fromList

dayTwo :: IO ()
dayTwo = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
