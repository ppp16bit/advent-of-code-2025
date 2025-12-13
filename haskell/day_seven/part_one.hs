import System.Environment (getArgs)
import Data.List (foldl')
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set

type Grid  = [String]
type Beams = Set.Set Int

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

step :: (Int, Beams) -> String -> (Int, Beams)
step (count, beams) row =
  let (newSplits, nextBeams) =
        Set.foldl'
          (process row)
          (0, Set.empty)
          beams
  in (count + newSplits, nextBeams)

process :: String -> (Int, Beams) -> Int -> (Int, Beams)
process row (splits, acc) x
  | x < 0 || x >= length row = (splits, acc)
  | row !! x == '^' =
      ( splits + 1
      , Set.insert (x - 1) (Set.insert (x + 1) acc)
      )
  | otherwise =
      (splits, Set.insert x acc)

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let grid = mapMaybe parse (lines input)
      (sx, sy) = start grid
      gridBelow = drop (sy + 1) grid
      (splits, _) = foldl' step (0, Set.singleton sx) gridBelow
  print splits
