import Data.Char (intToDigit)
import MUtils
import Numeric (showOct)

data Op = Append Int | Times Int | Divide Int | Swap Int Int | Octal | Backspace | Nop deriving (Show, Read, Eq)

apply :: Op -> Int -> Int
apply (Append n) x = 10 * x + n
apply (Times n) x = n * x
apply (Divide n) x = x `div` n
apply (Swap n m) x = show x |> replace (intToDigit n) (intToDigit m) |> readInt
apply Octal x = showOct x "" |> readInt
apply Backspace x = x `div` 10
apply Nop x = x

parseOp :: String -> Op
parseOp ('*' : n) = Times (readInt n)
parseOp ('/' : n) = Divide (readInt n)
parseOp "oct" = Octal
parseOp "bksp" = Backspace
parseOp s
  | '-' `elem` s = splitOn '-' s |> filter2 (/= '>') |> map readInt |> \[n, m] -> Swap n m
  | otherwise = Append (readInt s)

parseOps :: [String] -> [Op]
parseOps s = head s |> splitOn ' ' |> map (init . tail) |> map parseOp

part1 :: [String] -> Int
part1 s = combinations3 ops ops ops |> map (\(o1, o2, o3) -> 0 |> apply o1 |> apply o2 |> apply o3) |> uniqueSet |> sum where ops = Nop : (parseOps s)

apply2 :: Op -> Int -> Int
apply2 op n = let n' = apply op n in if n' >= 10000 then n else n'

part2 :: [String] -> Int
part2 s = allReachableStates (\x -> map (`apply2` x) (parseOps s)) 0 |> sum

test = ["[9] [*9] [/2] [1->9] [oct] [bksp]"]