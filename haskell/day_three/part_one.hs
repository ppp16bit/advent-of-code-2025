import System.Environment (getArgs)
import Data.Char (digitToInt)

twoMax4Line :: String -> Integer
twoMax4Line s =
  let ds = map (toInteger . digitToInt) s
      go [] best = best
      go (x:xs) best =
        let best' = maximum (best : [10 * x + y | y <- xs])
        in go xs best'
  in go ds 0

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  print $ sum (map twoMax4Line (lines input))