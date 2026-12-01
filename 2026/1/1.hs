import System.IO
import System.Environment
import Data.Maybe (listToMaybe, fromMaybe)
import Data.List
import Data.Ord (Down(..))


main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    numbers = group . sort . map (read :: String -> Int) . lines
    counts = map (\n -> (head n, length n)) . numbers
    countsDwn = sortOn (Down . snd) . counts
    countsUp = sortOn snd . counts
    answer = product . fst . unzip . (take 3) 
    partOne = answer $ countsDwn input
    partTwo = answer $ countsUp input

  putStrLn $ ("part One: " ++) $ show partOne
  putStrLn $ ("part Two: " ++) $ show partTwo
