import Data.List
import MUtils

data Key = Known Char | Unknown deriving (Show, Read, Eq)

buildKey :: String -> Int -> [Key]
buildKey _ 0 = []
buildKey (x : xs) n
  | x == '?' = Unknown : (buildKey xs (n - 1))
  | otherwise = (Known x) : (buildKey xs (n - 1))

checkMatch :: String -> [Key] -> Bool
checkMatch [] _ = True
checkMatch ('?' : xs) (k : ks) = checkMatch xs (ks ++ [k])
checkMatch (x : xs) (Unknown : ks) = checkMatch xs (ks ++ [Known x])
checkMatch (x : xs) ((Known k) : ks) = if x /= k then False else checkMatch xs (ks ++ [Known k])

shortestKey :: Int -> String -> Int
shortestKey n s = if checkMatch s (buildKey s n) then n else shortestKey (n + 1) s

part1 :: [String] -> Int
part1 s = map (shortestKey 1) s |> sum

part2 :: [String] -> Int
part2 = part1 . singleton . concat

test = ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]