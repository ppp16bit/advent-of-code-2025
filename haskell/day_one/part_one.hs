import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)

type Position = Int

parseLine :: String -> Maybe (String, Int)
parseLine [] = Nothing
parseLine (d:rest)
  | d == 'L' || d == 'R' =
      case reads rest :: [(Int, String)] of
        ((n,_):_) -> Just ([d], n `mod` 100)
        _         -> Nothing
  | otherwise = Nothing

countZeros :: [(String, Int)] -> Int
countZeros ops =
  let
    step :: (Position, Int) -> (String, Int) -> (Position, Int)
    step (pos, cnt) (dir, n) =
      let delta = if dir == "R" then n else (-n)
          pos'  = (pos + delta) `mod` 100
          cnt'  = cnt + if pos' == 0 then 1 else 0
      in (pos', cnt')
    (_, total) = foldl' step (50, 0) ops
  in total

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let ops = mapMaybe parseLine (lines input)
  print (countZeros ops)
