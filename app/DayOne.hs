module DayOne where

import qualified Data.IntMultiSet as IMS
import Data.List
import Data.Ord (Down (..), comparing)

readInput :: IO [Int]
readInput = do
    contents <- readFile "inputs/DayOne.txt"
    pure $ read <$> lines contents

partOne :: [Int] -> Int
partOne = product . map fst . take 3 . sortBy (comparing (Down . snd)) . IMS.toOccurList . IMS.fromList

partTwo :: [Int] -> Int
partTwo = product . map fst . take 3 . sortBy (comparing snd) . IMS.toOccurList . IMS.fromList

dayOne :: IO ()
dayOne = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
