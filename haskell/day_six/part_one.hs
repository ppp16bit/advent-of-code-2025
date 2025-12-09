import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)

trim :: String -> String
trim = f . f
  where f = reverse . dropWhile (== ' ')

readInt :: String -> Maybe Integer
readInt s =
  case reads s of
    [(n,"")] -> Just n
    _        -> Nothing

padLines :: [String] -> [String]
padLines ls =
  let w = maximum (map length ls)
  in map (\s -> s ++ replicate (w - length s) ' ') ls

isBlankCol :: [String] -> Int -> Bool
isBlankCol rows j = all (\r -> (rows !! r) !! j == ' ') [0 .. length rows - 1]

colRanges :: [String] -> [(Int, Int)]
colRanges rows =
  let w = length (head rows)
      go j acc cur
        | j >= w =
            case cur of
              Nothing      -> reverse acc
              Just (a,_) -> reverse ((a, j-1):acc)
        | isBlankCol rows j =
            case cur of
              Nothing      -> go (j+1) acc Nothing
              Just (a,_) -> go (j+1) ((a, j-1):acc) Nothing
        | otherwise =
            case cur of
              Nothing -> go (j+1) acc (Just (j,j))
              Just (a,_) -> go (j+1) acc (Just (a,j))
  in go 0 [] Nothing

evalRange :: [String] -> (Int, Int) -> Integer
evalRange rows (a,b) =
  let h = length rows
      w = b - a + 1
      sub r = take w (drop a (rows !! r))
      opChar =
        case filter (`elem` "+*") (sub (h-1)) of
          (c:_) -> c
          []    -> error ":<"
      numStrs = map trim [ sub r | r <- [0 .. h-2] ]
      nums = mapMaybe readInt (filter (not . null) numStrs)
  in case opChar of
       '+' -> foldl' (+) 0 nums
       '*' -> foldl' (*) 1 nums
       _   -> error ":<<"

solve :: String -> Integer
solve input =
  let ls = lines input
      rows = padLines ls
      ranges = colRanges rows
      results = map (evalRange rows) ranges
  in sum results

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
             (fn:_) -> readFile fn
             _      -> getContents
  print (solve input)