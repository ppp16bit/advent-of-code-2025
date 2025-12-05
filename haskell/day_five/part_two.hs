import Data.List (foldl', sort)
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)
import Text.ParserCombinators.ReadPrec (step)

type Range = (Int, Int)

parse :: String -> Maybe Range
parse str =
    case span (/='-') str of
        (a,'-':b) -> Just (read a, read b)
        _ -> Nothing

merge :: [Range] -> [Range]
merge = foldl' step []
    where
        step [] r = [r]
        step acc@(x:xs) r =
            let (a1,b1) = x
                (a2,b2) = r
            in if a2 <= b1 + 1
                then (a1, max b1 b2) : xs
                else r : acc

main :: IO ()
main = do
    args <- getArgs
    input <- case args of
        (fn:_) -> readFile fn
        _      -> getContents
    let ls = lines input
        ranges = mapMaybe parse (takeWhile (/="") ls)
        sorted = sort ranges
        merged = reverse (merge sorted)
        total = sum [b - a + 1 | (a,b) <- merged]
    print total