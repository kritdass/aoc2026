module DayThree where

import Data.List
import Data.Set (Set)
import qualified Data.Set as Set

type Point = (Int, Int)
type Square = (Point, Point, Point, Point)

sortSquare :: Square -> Square
sortSquare (a, b, c, d) =
    case sort [a, b, c, d] of
        [a', b', c', d'] -> (a', b', c', d')
        _ -> error "Impossible"

countSquaresWith :: (Point -> Point -> [(Point, Point)]) -> Set Point -> Int
countSquaresWith corners trees =
    Set.size . Set.fromList $
        [ sortSquare (a, b, c, d)
        | a <- trees'
        , b <- trees'
        , a < b
        , (c, d) <- corners a b
        , Set.member c trees
        , Set.member d trees
        ]
  where
    trees' = Set.toList trees

corners1 :: Point -> Point -> [(Point, Point)]
corners1 (x1, y1) (x2, y2)
    | dx /= 0 && dx == dy = [((x1, y2), (x2, y1))]
    | otherwise = []
  where
    dx = abs (x2 - x1)
    dy = abs (y2 - y1)

corners2 :: Point -> Point -> [(Point, Point)]
corners2 (x1, y1) (x2, y2) =
    [ ((x1 - dy, y1 + dx), (x2 - dy, y2 + dx))
    , ((x1 + dy, y1 - dx), (x2 + dy, y2 - dx))
    ]
  where
    dx = x2 - x1
    dy = y2 - y1

mapToTrees :: [String] -> Set Point
mapToTrees rows =
    Set.fromDistinctAscList
        [ (r, c)
        | (r, line) <- zip [1 ..] rows
        , (c, '#') <- zip [1 ..] line
        ]

partOne :: Set Point -> Int
partOne = countSquaresWith corners1

partTwo :: Set Point -> Int
partTwo = countSquaresWith corners2

readInput :: IO (Set (Int, Int))
readInput = do
    contents <- readFile "inputs/DayThree.txt"
    pure . mapToTrees . lines $ contents

dayThree :: IO ()
dayThree = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
