module DayEleven where

import Data.List

data Conditional = IfLT Int | IfGT Int | Unconditional
data Instruction = Add Int Conditional | Subtract Int Conditional
type Interval = (Int, Int)

parseInstruction :: String -> Instruction
parseInstruction s = case words s of
    ["acc", "=", "acc", "+", x] -> Add (read x) Unconditional
    ["acc", "=", x, "-", "acc"] -> Subtract (read x) Unconditional
    ["acc", "=", "acc", "+", x, "if", "acc", "<", y] -> Add (read x) (IfLT (read y))
    ["acc", "=", x, "-", "acc", "if", "acc", "<", y] -> Subtract (read x) (IfLT (read y))
    ["acc", "=", "acc", "+", x, "if", "acc", ">", y] -> Add (read x) (IfGT (read y))
    ["acc", "=", x, "-", "acc", "if", "acc", ">", y] -> Subtract (read x) (IfGT (read y))
    _ -> error "Invalid input"

readInput :: IO [Instruction]
readInput = do
    contents <- readFile "inputs/DayEleven.txt"
    pure $ parseInstruction <$> lines contents

executeInstruction :: Int -> Instruction -> Int
executeInstruction acc (Add x Unconditional) = acc + x
executeInstruction acc (Subtract x Unconditional) = x - acc
executeInstruction acc (Add x (IfLT y)) = if acc < y then acc + x else acc
executeInstruction acc (Subtract x (IfLT y)) = if acc < y then x - acc else acc
executeInstruction acc (Add x (IfGT y)) = if acc > y then acc + x else acc
executeInstruction acc (Subtract x (IfGT y)) = if acc > y then x - acc else acc

partOne :: [Instruction] -> Int
partOne = foldl' executeInstruction 2026

clamp :: Int -> Int -> Interval -> [Interval]
clamp lo hi (l, h) = [(max lo l, min hi h) | max lo l <= min hi h]

merge :: [Interval] -> [Interval]
merge = foldr join [] . sort
  where
    join iv [] = [iv]
    join (l, h) ((l', h') : rest)
        | l' <= h + 1 = (l, max h h') : rest
        | otherwise = (l, h) : (l', h') : rest

backtrack :: Instruction -> Interval -> [Interval]
backtrack (Add x Unconditional) (l, h) = [(l - x, h - x)]
backtrack (Subtract x Unconditional) (l, h) = [(x - h, x - l)]
backtrack (Add x (IfLT z)) (l, h) = clamp minBound (z - 1) (l - x, h - x) ++ clamp z maxBound (l, h)
backtrack (Subtract x (IfLT z)) (l, h) = clamp minBound (z - 1) (x - h, x - l) ++ clamp z maxBound (l, h)
backtrack (Add x (IfGT z)) (l, h) = clamp (z + 1) maxBound (l - x, h - x) ++ clamp minBound z (l, h)
backtrack (Subtract x (IfGT z)) (l, h) = clamp (z + 1) maxBound (x - h, x - l) ++ clamp minBound z (l, h)

lenInterval :: Interval -> Int
lenInterval (l, h) = h - l + 1

partTwo :: [Instruction] -> Int
partTwo = sum . map lenInterval . foldr (((merge .) . concatMap . backtrack)) [(2026, 2026)]

dayEleven :: IO ()
dayEleven = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
