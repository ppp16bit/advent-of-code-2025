import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)
import Data.Char (isDigit)
import qualified Data.Set as S

clean :: String -> String
clean = filter (\c -> isDigit c || c == '-' || c == ',')

splitBy :: Char -> String -> [String]
splitBy _ [] = []
splitBy c s =
  let (chunk, rest) = break (== c) s
  in chunk : case rest of
               []     -> []
               (_:xs) -> splitBy c xs

parseRange :: String -> Maybe (Integer, Integer)
parseRange s =
  case span isDigit s of
    (a, '-':b) | all isDigit a && all isDigit b -> Just (read a, read b)
    _ -> Nothing

ceilDiv :: Integer -> Integer -> Integer
ceilDiv x y = (x + y - 1) `div` y

repunit :: Integer -> Integer -> Integer
repunit k t =
  let ten = 10 :: Integer
      num = ten ^ (k * t) - 1
      den = ten ^ k - 1
  in num `div` den

repeatedsInRange :: (Integer,Integer) -> S.Set Integer
repeatedsInRange (a,b) =
  let maxLen = length (show b)
      combos = [(k,t) | t <- [2..maxLen], k <- [1..(maxLen `div` t)]]
      insertFor (k,t) acc =
        let r = repunit (toInteger k) (toInteger t)
            pMinDigits = 10 ^ (k-1)
            pMaxDigits = 10 ^ k - 1
            pmin = ceilDiv a r
            pmax = b `div` r
            lowP = max pmin (toInteger pMinDigits)
            highP = min pmax (toInteger pMaxDigits)
        in if lowP <= highP
             then S.union acc (S.fromAscList [p * r | p <- [lowP..highP]])
             else acc
  in foldr insertFor S.empty combos

sumInvalidFromRanges :: [(Integer,Integer)] -> Integer
sumInvalidFromRanges ranges =
  let allSet = foldl' (\acc r -> S.union acc (repeatedsInRange r)) S.empty ranges
  in S.foldl' (+) 0 allSet

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let raw = clean input
      parts = mapMaybe parseRange (splitBy ',' raw)
      result = sumInvalidFromRanges parts
  print result
