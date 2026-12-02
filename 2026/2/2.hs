import System.IO
import System.Environment
import Data.Maybe (fromMaybe, listToMaybe)
import Data.List
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Ord (Down(..))

precalc :: Map (Char, Char) Int
precalc = Map.fromList [(p, calcDist p) | p <- lst]
  where 
    start = Map.empty :: Map (Char, Char) Int
    wyp = "roygbv"
    calcDist (a,b) = if dist > 0 then dist else dist + length wyp
      where
        dist = idxB - idxA
        idxA = idx a wyp
        idxB = idx b wyp
        idx e l = case elemIndex e l of
                Just i -> i + 1
                _ -> error "Unexpected"
    lst = [(a,b) | a <-wyp, b <-wyp]

main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    normalInput = filter (/= '\n') input

    lkup k = case Map.lookup k precalc of
                 Just v -> v
                 Nothing -> error $ ("Unexpected: " ++) $ show k

    
    prog = ['r'] ++ normalInput
    partOne = sum $ map lkup $ zip prog $ drop 1 prog

    p2 [_] = 0
    p2 (p:pr) = v + p2 srtd
      where
        srtd = sortOn (\v -> Down $ lkup (p, v)) pr
        v = lkup (p, head srtd)
    partTwo =  p2 ('r':normalInput)

  putStrLn $ ("Part One: " ++) $ show partOne
  putStrLn $ ("Part Two: " ++) $ show partTwo
