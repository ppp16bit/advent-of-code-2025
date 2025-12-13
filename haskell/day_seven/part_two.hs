import System.Environment (getArgs)
import Data.Maybe (mapMaybe)
import Data.List (foldl')
import qualified Data.Map.Strict as Map

type Grid = [String]
type Counts = Map.Map Int Integer

parse :: String -> Maybe String
parse = Just

start :: Grid -> (Int, Int)
start grid =
  head
    [ (x, y)
    | (y, row) <- zip [0..] grid
    , (x, c)   <- zip [0..] row
    , c == 'S'
    ]

step :: Counts -> String -> Counts
step counts row =
  Map.fromListWith (+) $
    concatMap (advance row) (Map.toList counts)

advance :: String -> (Int, Integer) -> [(Int, Integer)]
advance row (x, n)
  | x < 0 || x >= length row = []
  | row !! x == '^' =
      [ (x - 1, n)
      , (x + 1, n)
      ]
  | otherwise =
      [ (x, n) ]

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let grid = mapMaybe parseLine (lines input)
      (sx, sy) = findStart grid
      below = drop (sy + 1) grid
      finalCounts = foldl' step (Map.singleton sx 1) below
  print (sum (Map.elems finalCounts))
