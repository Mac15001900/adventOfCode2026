import Data.List
import Data.Map qualified as Map
import GridUtils
import MUtils

type Forest = Grid Bool

type Square = [Point]

parse :: [String] -> Forest
parse xs = map2 (== '#') xs |> gridFromList

countSquares :: Forest -> Int -> Point -> Int
countSquares f size p
  | all (\p' -> Map.member p' f) square = (if all (\p' -> f Map.! p') square then 1 else 0) + countSquares f (size + 1) p
  | otherwise = 0
  where
    square = makeSquare p size 0

part1 :: [String] -> Int
part1 s = allPointsInGrid f |> map (countSquares f 1) |> sum where f = parse s

makeSquare :: Point -> Int -> Int -> Square
makeSquare (x, y) n r = [(x, y), (x + n - r, y + r), (x - r, y + n - r), (x + n - 2 * r, y + n)]

allSquares :: Point -> Int -> [Square]
allSquares p 0 = []
allSquares p maxN = (map (makeSquare p maxN) [0 .. (maxN - 1)]) ++ (allSquares p (maxN - 1))

part2 :: [String] -> Int
part2 s = allPointsInGrid f |> filter (f Map.!) |> map (\(x, y) -> allSquares (x, y) (max (mx - x) (my - y))) |> count2 (all (\p -> Map.member p f && f Map.! p))
  where
    f = parse s
    (mx, my) = gridBounds f

test5 = ["#.#.#", ".....", "#.#.#", ".....", "#.#.#"]

test30 = ["#####", "#####", "#####", "#####", "#####"]

test5' = ["#.###", ".##.#", "##.##", ".#.#.", ".##.#"]

test196' = ["#######", "#######", "#######", "#######", "#######", "#######", "#######"]