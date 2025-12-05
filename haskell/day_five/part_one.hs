import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)

parse :: String -> (Int, Int)
parse s =
    let (a, rest) = span (/='-') s
        b = drop 1 rest
    in (read a, read b)

fresh :: [(Int, Int)] -> Int -> Bool
fresh ranges x =
    any (\(a,b) -> x >= a && x <= b) ranges

main :: IO ()
main = do
    args <- getArgs
    input <- case args of
        (fn:_) -> readFile fn
        _      -> getContents
    let ls = lines input
        (rangeLines, idLines0) = break null ls
        idLines = drop 1 idLines0
        ranges = map parse rangeLines
        ids = map read idLines
        freshCount = length (filter (fresh ranges) ids)
    print freshCount