module DaySeven where

import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M

type Equation = (Map String Rational, (Rational, Rational))

parseLine :: String -> Equation
parseLine line = case words line of
    [x, "is", "at", c] -> (M.singleton x 1, coords c)
    [y, "is", c, "from", x] -> (M.fromListWith (+) [(y, 1), (x, -1)], coords c)
    [z, "is", "between", x, "and", y] -> (M.fromListWith (+) [(z, 2), (x, -1), (y, -1)], (0, 0))
    _ -> error "Could not parse line"
  where
    parseInt :: String -> Rational
    parseInt ('+' : x) = parseInt x
    parseInt x = fromInteger (read x)
    coords :: String -> (Rational, Rational)
    coords s = case splitOn "," s of
        [x, y] -> (parseInt x, parseInt y)
        _ -> error "Could not parse coordinates"

eliminate :: Equation -> Equation -> Equation
eliminate (lhs, (a, b)) eqn@(lhs', (a', b')) = case lhs' M.!? p of
    Just w ->
        ( M.filter
            (/= 0)
            (M.unionWith (+) lhs' ((negate . (* c)) <$> lhs))
        , (a' - c * a, b' - c * b)
        )
      where
        c = w / k
    Nothing -> eqn
  where
    (p, k) = M.findMin lhs

jordan :: [Equation] -> [Equation]
jordan = jordan' []
  where
    jordan' done [] = done
    jordan' done ((lhs, _) : todo) | M.null lhs = jordan' done todo
    jordan' done (pivot : todo) =
        jordan'
            (pivot : (eliminate pivot <$> done))
            (eliminate pivot <$> todo)

location :: String -> [Equation] -> (Int, Int)
location target eqns =
    case [ (a / w, b / w)
         | (lhs, (a, b)) <- eqns
         , [(n, w)] <- [M.toList lhs]
         , n == target
         ] of
        (x, y) : _ -> (round x, round y)
        [] -> error "Not uniquely determined"

readInput :: IO [Equation]
readInput = do
    contents <- readFile "inputs/DaySeven.txt"
    pure $ jordan (parseLine <$> lines contents)

partOne :: [Equation] -> (Int, Int)
partOne = location "SHOVEL"

partTwo :: [Equation] -> (Int, Int)
partTwo = location "X"

daySeven :: IO ()
daySeven = do
    input <- readInput
    putStrLn $ "Part One answer: " ++ show (partOne input)
    putStrLn $ "Part Two answer: " ++ show (partTwo input)
