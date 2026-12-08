module DayEight where

import Data.Bifunctor (first, second)
import Data.Vector.Unboxed (Vector)
import qualified Data.Vector.Unboxed as V

type Params = (Vector Char, (Int, Int))

readInput :: IO Params
readInput = do
    contents <- readFile "inputs/DayEight.txt"
    case words <$> lines contents of
        [ ["Seed:", seed]
            , ["Password", "start:", start]
            , ["Password", "length:", len]
            ] -> pure (V.fromList seed, (read start, read len))
        _ -> error "Invalid input"

pos :: Int -> Int -> Int
pos l p
    | p <= l = p - 1
    | otherwise = pos l p'
  where
    m = p - l
    n = ceiling $ (((sqrt . fromIntegral) (8 * m + 1) - 1) / 2 :: Double)
    j = m - n * (n - 1) `div` 2
    p' = 2 * n - j

password :: Params -> String
password (seed, (start, len)) = (seed V.!) . pos (V.length seed) <$> [start .. start + len - 1]

partOne :: Params -> String
partOne = password

partTwo :: Params -> String
partTwo = password . (second . first) (+ 100000000000000)

dayEight :: IO ()
dayEight = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ partOne input
    putStrLn $ "Part Two answer: " ++ partTwo input
