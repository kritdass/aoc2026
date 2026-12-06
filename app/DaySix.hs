module DaySix where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List.Split (splitOn)

type Graph = IntMap IntSet
type Layout = IntMap (Int, Int)

parseLine :: String -> Graph -> Graph
parseLine line =
    case splitOn "-" line of
        [vStr, usStr] -> foldl' (.) id updates
          where
            v = read vStr
            us = read <$> splitOn "," usStr
            updates =
                (IM.insertWith IS.union v (IS.fromList us))
                    : [IM.insertWith IS.union u (IS.singleton v) | u <- us]
        _ -> error "Invalid line"

dists :: Graph -> Int -> IntMap Int
dists graph start = bfs IM.empty (IS.singleton start) 0
  where
    bfs :: IntMap Int -> IntSet -> Int -> IntMap Int
    bfs visited frontier dist
        | IS.null frontier = visited
        | otherwise = bfs visited' frontier' dist'
      where
        visited' = visited <> IM.fromSet (const dist) frontier
        frontier' =
            IS.filter
                (`IM.notMember` visited')
                (IS.foldMap (graph IM.!) frontier)
        dist' = dist + 1

layouts :: Int -> Graph -> [Layout]
layouts n graph =
    [ IM.intersectionWith coord fromA fromB
    | a <- corners
    , let fromA = dists graph a
    , b <- corners
    , fromA IM.! b == n - 1
    , let fromB = dists graph b
    ]
  where
    corners = IM.keys $ IM.filter ((== 2) . IS.size) graph
    coord da db = (x, da - x)
      where
        x = (da - db + n - 1) `div` 2

readInput :: IO Graph
readInput = do
    contents <- readFile "inputs/DaySix.txt"
    pure $ foldl' (flip parseLine) IM.empty (lines contents)

partOne :: Int -> [Layout] -> Int
partOne n ls = case ls of
    layout : _ | [v] <- IM.keys (IM.filter (== (c, c)) layout) -> v
    _ -> error "Could not find center"
  where
    c = (n - 1) `div` 2

partTwo :: [Layout] -> (Int, Int)
partTwo ls = case candidates of
    [x] -> x
    _ -> error "Coordinates could not be found"
  where
    (x1, y1) = (47, 30)
    (x2, y2) = (29, 59)
    (x3, y3) = (56, 35)

    layout !@ i = (x + x1 - x1', y + y1 - y1')
      where
        (x, y) = layout IM.! i
        (x1', y1') = layout IM.! 1

    candidates =
        [ layout !@ 2026
        | layout <- ls
        , layout !@ 2 == (x2, y2)
        , layout !@ 3 == (x3, y3)
        ]

daySix :: IO ()
daySix = do
    graph <- readInput
    let n = round . sqrt . (fromIntegral :: Int -> Double) . IM.size $ graph
    let ls = layouts n graph
    putStrLn $ "Part One answer: " ++ show (partOne n ls)
    putStrLn $ "Part Two answer: " ++ show (partTwo ls)
