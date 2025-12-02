import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)
import Data.Char (isDigit)

repeatedTwice :: Int -> Bool
repeatedTwice n =
  let s = show n
      len = length s
  in  even len &&
      let (a,b) = splitAt (len `div` 2) s
      in a == b

splitBy :: Char -> String -> [String]
splitBy _ [] = []
splitBy c s =
  let (chunk, rest) = break (==c) s
  in chunk : case rest of
               []     -> []
               (_:xs) -> splitBy c xs

parseRange :: String -> Maybe [Int]
parseRange s =
  let (a, rest) = span isDigit s
  in case rest of
       ('-':bStr) | all isDigit bStr ->
           let a' = read a
               b' = read bStr
           in Just [a'..b']
       _ -> Nothing

parseInput :: String -> [Int]
parseInput = concat . mapMaybe parseRange . splitBy ','

sumInvalid :: [Int] -> Int
sumInvalid = foldl' (\acc x -> if repeatedTwice x then acc + x else acc) 0

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let ids = parseInput (filter (/=' ') input)
  print (sumInvalid ids)