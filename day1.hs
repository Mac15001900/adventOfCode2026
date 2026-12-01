import MUtils
import Data.List

solve :: Bool -> [String] -> Int
solve rev xs = unique' xs' |> zipF (\x-> countEqual x xs') |> sortOn snd |> (if rev then reverse else id) |> take 3 |> map fst |> product where xs' = map readInt xs

part1 :: [String] -> Int
part1 = solve True

part2 :: [String] -> Int
part2 = solve False


test :: [String]
test = ["57","57","55","57","76","78","57","45","43","78","43","76","43","78","57","45","57","76","43","43","76"]