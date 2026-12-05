import System.IO
import System.Environment
import Data.Maybe (listToMaybe, fromMaybe)
import Text.Read (readMaybe)
import Numeric (showOct)
import Data.Char (isDigit)
import Data.List
import qualified Data.Set as Set
import Data.Set (Set)

parseInput :: String -> [String]
parseInput [] = []
parseInput str =
  case dropWhile (/= '[') str of
    [] -> []
    ('[':rest) ->
      let
        (button, after) = span (/=']') rest
      in button:parseInput (drop 1 after)
    _ -> []

buttonCombs :: [String] -> [[String]]
buttonCombs btns = concatMap (combs btns) [1..3]
  where
    combs :: [a] -> Int -> [[a]]
    combs _ 0 = [[]]
    combs [] _ = []
    combs cs n = [i:is | i <- cs, is <- combs cs (n - 1)]

pressButton :: String -> Int -> Int
pressButton "oct" state = read $ showOct state ""
pressButton "bksp" state = fromMaybe 0 val
  where val = readMaybe $ init $ show state
pressButton ('*':rest) state = state * val
  where val = read rest
pressButton ('/':rest) state = state `div` val
  where val = read rest
pressButton (a:'-':'>':b:[]) state = read newState
  where newState = map (\c -> if c == a then b else c) $ show state
pressButton str state
  | all isDigit str = read $ (show state) ++ str
  | otherwise = error $ "unexpected: " ++ str

dfsButtons :: [String] -> Int -> Set Int -> Set Int
dfsButtons btns state seen
  | length (show state) > 4 = seen
  | Set.member state seen = seen
  | otherwise = foldl' fn seen' btns
    where
      seen' = Set.insert state seen
      fn = \st b -> dfsButtons btns (pressButton b state) st

main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    buttons = parseInput input
    partOne = sum $ nub $ map (foldr pressButton 0) (buttonCombs buttons)
    partTwo = sum $ Set.toList $ dfsButtons buttons 0 Set.empty

  putStrLn $ ("Part One: " ++) $ show partOne
  putStrLn $ ("Part Two: " ++) $ show partTwo 
