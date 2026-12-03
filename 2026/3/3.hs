import System.IO
import System.Environment
import Data.Maybe (fromMaybe, listToMaybe)

type Coord = (Int, Int)
type Square = [Coord]

atPos :: Coord -> [String] -> Char
atPos (x, y) m = m !! y !! x

calcSquaresP1 :: Int -> Coord -> [Square]
calcSquaresP1 lim (x, y) =
  [[(x, y + n), (x + n, y), (x + n, y + n)]
    | n <- takeWhile(\i -> x + i < lim && y + i < lim) [1..]]

-- ....0..
-- .......
-- 3......
-- .......
-- ......1
-- .......
-- ..2....
--
-- L = dX + dY
-- p1 = (x0 + dX, y0 + dY)
-- p2 = (x1 - dY, y1 + dX) = (x0 + dX - dY, y0 + dY + dX)
-- p3 = (x2 - dX, y2 - dY) = (x0 - dY, y0 + dX)

calcSquaresP2 :: Int -> Coord -> [Square]
calcSquaresP2 lim (x, y) = filter (all inBounds) $ go 1 0
  where
    inBounds (pX, pY) = pX >= 0 && pY >= 0 && pX < lim && pY < lim
    go d dX
      | d >= lim = []
      | dX >= d = go (d + 1) 0
      | otherwise = ([p1, p2, p3]):go d (dX + 1)
        where
          dY = d - dX
          p1 = (x + dX, y + dY)
          p2 = (x - dY + dX, y + dY + dX)
          p3 = (x - dY, y + dX)

solve :: (Int -> Coord -> [Square]) -> [String] -> Int
solve fn treeMap = length actualSquares
  where
    lim = length treeMap
    allCoords = [(x, y) | x <- [0 .. lim - 1], y <- [0 .. lim - 1]]
    treeCoords = filter (\p -> (atPos p treeMap) == '#') allCoords
    possibleSquares = concatMap (fn lim) treeCoords
    actualSquares = filter (all (\c -> atPos c treeMap == '#')) possibleSquares

main :: IO ()
main = do
  input <- getArgs >>= readFile . fromMaybe "input.txt" . listToMaybe
  let
    treeMap = lines input
    partOne = solve calcSquaresP1 treeMap
    partTwo = solve calcSquaresP2 treeMap

  putStrLn $ ("Part One: " ++) $ show partOne
  putStrLn $ ("Part Two: " ++) $ show partTwo
