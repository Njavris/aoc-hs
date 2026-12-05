import System.IO
import System.Environment
import Data.Maybe (listToMaybe, fromMaybe)
import Data.List (inits)

findInstrs :: String -> Int
findInstrs bar = go bar keys
  where
    isMatch :: String -> String -> Bool
    isMatch "" _ = True
    isMatch (b:bs) (i:is)
      | b /= '?' && b /= i = False
      | otherwise = isMatch bs is

    colSeq :: String -> Int -> [String]
    colSeq _ 0 = [""]
    colSeq [] _ = []
    colSeq cs n = [i:is | i <- cs, is <- colSeq cs (n - 1)]

    keys :: [String]
    keys = concatMap (colSeq "roygbv") [1..]

    go a (b:bs)
      | isMatch a (cycle b) = length b
      | otherwise = go a bs

p2IsMatch :: String -> String -> Bool
p2IsMatch "" _ = True
p2IsMatch (b:bs) (i:is)
  | b /= i && b /= '?' && i /= '?' = False
  | otherwise = p2IsMatch bs is

p2Match :: String -> String -> Bool
p2Match _ "" = False
p2Match b i = p2IsMatch b $ cycle i

main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    partOne = sum $ map findInstrs $ lines input

    normInput = filter (/= '\n') input
    p2Input = filter (any (/= '?')) $ inits normInput
    partTwo = length $ head $ filter (p2Match normInput) p2Input

  putStrLn $ ("Part One: " ++) $ show partOne
  putStrLn $ ("Part Two: " ++) $ show partTwo
