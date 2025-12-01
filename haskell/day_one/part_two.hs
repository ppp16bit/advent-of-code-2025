import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)

parseLine :: String -> Maybe (Char, Int)
parseLine [] = Nothing
parseLine (d:rest)
  | d == 'L' || d == 'R' =
      case reads rest :: [(Int, String)] of
        ((n,_):_) -> Just (d, n)
        _         -> Nothing
  | otherwise = Nothing

positionsDuring :: Int -> Int -> Char -> [Int]
positionsDuring start n dir =
  let step = if dir == 'R' then 1 else -1
  in map (\i -> (start + i * step) `mod` 100) [1..n]

countZeros :: [(Char, Int)] -> Int
countZeros ops =
  let stepFunc (pos, cnt) (dir, n) =
        let passed = positionsDuring pos n dir
            zeros = length $ filter (==0) passed
            pos' = last passed
        in (pos', cnt + zeros)
      (_, total) = foldl' stepFunc (50, 0) ops
  in total

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let ops = mapMaybe parseLine (lines input)
  print (countZeros ops)
