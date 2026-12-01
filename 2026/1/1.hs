import System.IO
import System.Environment
import Data.Maybe (listToMaybe, fromMaybe)
import Data.List
import Data.Ord (Down(..))


main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    parsed = group . sort . map (read :: String -> Int) . lines
    counts = map (\n -> (head n, length n)) . parsed
    partOne = sortOn (Down . snd) . counts
    partTwo = sortOn snd . counts
    mulTop = product . fst . unzip . (take 3) 

  putStrLn $ ("part One: " ++) $ show $ mulTop $ partOne input
  putStrLn $ ("part Two: " ++) $ show $ mulTop $ partTwo input
