module DayTen where

import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S

data Tile = Path | Crystal | Robot | Shelter deriving (Eq)
type Region = Map (Int, Int) Tile

parseTile :: Char -> Tile
parseTile '.' = Path
parseTile '#' = Crystal
parseTile '@' = Robot
parseTile 'S' = Shelter
parseTile _ = error "Invalid tile"

parseRegion :: String -> Region
parseRegion input =
    M.fromList
        [ ((r, c), parseTile ch)
        | (r, line) <- zip [1 ..] (lines input)
        , (c, ch) <- zip [1 ..] line
        ]

readInput :: IO [Region]
readInput = do
    contents <- readFile "inputs/DayTen.txt"
    pure $ parseRegion <$> splitOn "\n\n" contents

neighbours :: (Int, Int) -> Set (Int, Int)
neighbours (i, j) = S.fromList [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]

distances :: Region -> Map (Int, Int) Int
distances region = bfs 0 shelters (open S.\\ shelters) M.empty
  where
    shelters = M.keysSet (M.filter (== Shelter) region)
    open = M.keysSet (M.filter (/= Crystal) region)

    bfs d frontier unvisited found
        | S.null frontier = found
        | otherwise =
            bfs (d + 1) next (unvisited S.\\ next) (M.fromSet (const d) frontier `M.union` found)
      where
        next = S.filter (`S.member` unvisited) (foldMap neighbours frontier)

partOne' :: Region -> Int
partOne' region = (sum . map (dists M.!) . M.keys . M.filter (== Robot)) region
  where
    dists = distances region

partOne :: [Region] -> Int
partOne = product . map partOne'

partTwo' :: Region -> Int
partTwo' region = aStar (S.singleton (h robots, 0, robots)) S.empty
  where
    dists = distances region
    robots = M.keys (M.filter (== Robot) region)

    h = maximum . map (dists M.!)

    move (di, dj) (i, j) = case region M.!? (i', j') of
        Just Crystal -> (i, j)
        Nothing -> (i, j)
        Just _ -> (i', j')
      where
        (i', j') = (i + di, j + dj)

    aStar frontier seen = case S.minView frontier of
        Nothing -> error "No solution"
        Just ((_, d, ps), rest)
            | h ps == 0 -> d
            | ps `S.member` seen -> aStar rest seen
            | otherwise -> aStar (rest `S.union` next) (S.insert ps seen)
          where
            next =
                S.fromList
                    [ (d + 1 + h ps', d + 1, ps')
                    | dir <- [(1, 0), (-1, 0), (0, 1), (0, -1)]
                    , let ps' = move dir <$> ps
                    , length (S.fromList ps') == length ps
                    ]

partTwo :: [Region] -> Int
partTwo = product . map partTwo'

dayTen :: IO ()
dayTen = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
