module DayTwelve where

import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Set as S

type Grid = Map (Int, Int) Char
type Room = (Grid, Grid)
type RoomMap = Map Char Room
data Side = L | R | U | D deriving (Eq, Ord)
type Pos = (Int, Int)
type Door = (Side, Int)
type Links = Map (Door, Door) Int
type Node = (Pos, Door)
type Graph = Map Node [(Node, Int)]

parseGrid :: String -> Grid
parseGrid s = M.fromList [((r, c), ch) | (r, line) <- zip [1 ..] (lines s), (c, ch) <- zip [1 ..] line]

parseHeader :: String -> Char
parseHeader s = case words s of
    ["Room", room] | '"' : n : '"' : ":" <- room -> n
    _ -> error "Could not parse room header"

parseRooms :: RoomMap -> [String] -> RoomMap
parseRooms rooms (header : recursive : mundane : rest) = parseRooms rooms' rest
  where
    rooms' = M.insert (parseHeader header) (parseGrid recursive, parseGrid mundane) rooms
parseRooms rooms [] = rooms
parseRooms _ _ = error "Invalid input"

readInput :: IO RoomMap
readInput = do
    contents <- readFile "inputs/DayTwelve.txt"
    pure $ parseRooms M.empty (splitOn "\n\n" contents)

sides :: [Side]
sides = [L, R, U, D]

move :: Side -> Pos -> Pos
move L (r, c) = (r, c - 1)
move R (r, c) = (r, c + 1)
move U (r, c) = (r - 1, c)
move D (r, c) = (r + 1, c)

opposite :: Side -> Side
opposite L = R
opposite R = L
opposite U = D
opposite D = U

distances :: Graph -> Node -> Map Node Int
distances graph start = distances' (S.singleton (0, start)) M.empty
  where
    distances' queue done = case S.minView queue of
        Nothing -> done
        Just ((d, node), rest)
            | M.member node done -> distances' rest done
            | otherwise -> distances' (foldr S.insert rest (steps d node)) (M.insert node d done)
    steps d node = [(d + cost, next) | (next, cost) <- M.findWithDefault [] node graph]

tiles :: Map Char Links
tiles = M.fromList [('.', open), ('#', M.empty)]
  where
    open = M.fromList [(((a, 0), (b, 0)), 0) | a <- sides, b <- sides, a /= b]

combine :: Int -> Map Char Links -> Grid -> Links
combine width smaller grid =
    M.fromList
        [ ((a, b), d)
        | (a, from) <- outer
        , let reached = distances graph from
        , (b, to) <- outer
        , a /= b
        , Just d <- [M.lookup to reached]
        ]
  where
    inside =
        [ ((pos, from), ((pos, to), d))
        | (pos, name) <- M.toList grid
        , ((from, to), d) <- M.toList (smaller M.! name)
        ]
    doors = S.toList (S.fromList (map fst inside))
    between =
        [ ((pos, (side, i)), ((move side pos, (opposite side, i)), 1))
        | (pos, (side, i)) <- doors
        , M.member (move side pos) grid
        ]
    graph = M.fromListWith (++) [(node, [edge]) | (node, edge) <- inside ++ between]
    outer =
        [ ((side, along side pos * width + i), (pos, (side, i)))
        | (pos, (side, i)) <- doors
        , M.notMember (move side pos) grid
        ]
    along side (r, c)
        | side == L || side == R = r - 1
        | otherwise = c - 1

roomLinks :: RoomMap -> Int -> Map Char Links
roomLinks rooms 0 = M.map (combine 1 tiles . snd) rooms
roomLinks rooms level = M.map (combine width smaller . fst) rooms
  where
    width = fst (fst (M.findMax (fst (rooms M.! 'T')))) ^ level
    smaller = roomLinks rooms (level - 1)

partOne :: RoomMap -> Int
partOne rooms = minimum [d | (((L, _), (R, _)), d) <- M.toList workshop]
  where
    workshop = roomLinks rooms 9 M.! 'T'

partTwo :: RoomMap -> String
partTwo = const "⭐"

dayTwelve :: IO ()
dayTwelve = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ partTwo input
