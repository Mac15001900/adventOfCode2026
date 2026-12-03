import Data.Map qualified as Map
import GridUtils
import MUtils

type Square = [Point]

makeSquare :: Point -> Int -> Int -> Square
makeSquare (x, y) n r = [(x, y), (x + n - r, y + r), (x - r, y + n - r), (x + n - 2 * r, y + n)]

allSquares :: Bool -> Point -> Int -> [Square]
allSquares _ p 0 = []
allSquares False p maxN = map (\n -> makeSquare p n 0) [1 .. maxN]
allSquares True p maxN = (map (makeSquare p maxN) [0 .. (maxN - 1)]) ++ (allSquares True p (maxN - 1))

solve :: Bool -> [String] -> Int
solve p2 s = allPointsInGrid f |> filter (f Map.!) |> map (\(x, y) -> allSquares p2 (x, y) (max (mx - x) (my - y))) |> count2 (all (\p -> Map.member p f && f Map.! p))
  where
    f = map2 (== '#') s |> gridFromList
    (mx, my) = gridBounds f

part1 :: [String] -> Int
part1 = solve False

part2 :: [String] -> Int
part2 = solve True
