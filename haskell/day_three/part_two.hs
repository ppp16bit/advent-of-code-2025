import System.Environment (getArgs)
import Data.Char (digitToInt)
import Data.List (foldl')

pick12 :: String -> Integer
pick12 s =
  let ds = map digitToInt s
      k = 12
      toRemove0 = length ds - k

      go [] stack r = (stack, r)
      go (x:xs) stack r =
        case stack of
          (t:ts) | r > 0 && t < x -> go (x:xs) ts (r-1)
          _                       -> go xs (x:stack) r

      (stackAfter, rLeft) = go ds [] toRemove0
      finalStack = if rLeft > 0 then drop rLeft stackAfter else stackAfter
      chosen = take k (reverse finalStack)
  in foldl' (\acc d -> acc * 10 + toInteger d) 0 chosen

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  print $ sum (map pick12 (lines input))