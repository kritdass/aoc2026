module DayNine where

import Control.Monad (msum)
import Data.Graph (stronglyConnComp)
import Data.List
import Data.Map (Map)
import qualified Data.Map as M
import Prelude hiding (Left, Right)

type Coord = (Int, Int)
type Grid = Map Coord Char
data Direction = Up | Down | Left | Right deriving (Eq)
data Edge = Forced | Blocked | Open deriving (Eq)

tiles :: Map Char ([Direction], Int)
tiles =
    M.fromList
        [ ('|', ([Down, Up], 2))
        , ('-', ([Left, Right], 3))
        , ('F', ([Down, Right], 5))
        , ('7', ([Down, Left], 7))
        , ('L', ([Right, Up], 11))
        , ('J', ([Left, Up], 13))
        ]

parseGrid :: String -> Grid
parseGrid input =
    M.fromList
        [ ((r, c), ch)
        | (r, line) <- zip [1 ..] (lines input)
        , (c, ch) <- zip [1 ..] line
        ]

readInput :: IO Grid
readInput = do
    contents <- readFile "inputs/DayNine.txt"
    pure $ parseGrid contents

move :: Coord -> Direction -> Coord
move (i, j) Up = (i - 1, j)
move (i, j) Down = (i + 1, j)
move (i, j) Left = (i, j - 1)
move (i, j) Right = (i, j + 1)

opposite :: Direction -> Direction
opposite Up = Down
opposite Down = Up
opposite Left = Right
opposite Right = Left

dirToEdge :: Grid -> Coord -> Direction -> Edge
dirToEdge grid (i, j) dir = case grid M.!? move (i, j) dir of
    Nothing -> Blocked
    Just '#' -> Blocked
    Just '.' -> Open
    Just trace
        | opposite dir `elem` dirs -> Forced
        | otherwise -> Blocked
      where
        (dirs, _) = tiles M.! trace

deduce :: Grid -> Coord -> Maybe Char
deduce grid (i, j) = case (forced, open) of
    ([d1, d2], _) -> findShape [d1, d2]
    ([d1], [d2]) -> findShape [d1, d2]
    ([], [d1, d2]) -> findShape [d1, d2]
    _ -> Nothing
  where
    edges = [(d, dirToEdge grid (i, j) d) | d <- [Up, Down, Left, Right]]
    forced = [d | (d, Forced) <- edges]
    open = [d | (d, Open) <- edges]

    findShape ds = fst <$> (M.lookupMin $ M.filter (all (`elem` ds) . fst) tiles)

solve :: Grid -> Grid
solve grid
    | M.null found = grid
    | otherwise = solve (M.union found grid)
  where
    found = M.mapMaybeWithKey (\p _ -> deduce grid p) (M.filter (== '.') grid)

score :: Grid -> Int
score grid =
    sum
        [ base * (r + 1000 * (c - 1))
        | ((r, c), ch) <- M.toList grid
        , Just (_, base) <- [tiles M.!? ch]
        ]

options :: Grid -> Coord -> [Char]
options grid p =
    [ ch
    | (ch, (ds, _)) <- M.toList tiles
    , all ((/= Blocked) . dirToEdge grid p) ds
    , all (\d -> dirToEdge grid p d /= Forced || d `elem` ds) [Up, Down, Left, Right]
    ]

valid :: Grid -> Bool
valid grid = and (M.mapWithKey fits grid)
  where
    fits _ '#' = True
    fits p '.' = not . null $ options grid p
    fits p ch = ch `elem` options grid p

connected :: Grid -> Bool
connected grid = length (stronglyConnComp graph) == 1
  where
    graph = [(p, p, move p <$> exits p ch) | (p, ch) <- M.toList grid, ch /= '#']
    exits p '.' = filter ((/= Blocked) . dirToEdge grid p) [Up, Down, Left, Right]
    exits _ ch = fst $ tiles M.! ch

search :: Grid -> Maybe Grid
search grid
    | not (valid solved && connected solved) = Nothing
    | Just (p, _) <- M.lookupMin holes =
        msum $
            search . flip (M.insert p) solved <$> options solved p
    | otherwise = Just solved
  where
    solved = solve grid
    holes = M.filter (== '.') solved

partOne :: Grid -> Int
partOne = score . solve

partTwo :: Grid -> Int
partTwo = maybe (error "No solution") score . search

dayNine :: IO ()
dayNine = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
