import Data.List
import Data.Maybe (fromJust)
import MUtils

getLength :: Char -> String -> Int
getLength c [] = 0
getLength c (x : xs) = (((colorIndex x) - (colorIndex c) - 1) `mod` 6) + 1 + (getLength x xs)

colorIndex :: Char -> Int
colorIndex c = elemIndex c "roygbv" |> fromJust

part1 :: [String] -> Int
part1 s = head s |> getLength 'r'

part2 :: [String] -> Int
part2 s = head s |> sortOn ((* (-1)) . getLength 'r' . singleton) |> getLength 'r'
