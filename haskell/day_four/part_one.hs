import Data.List (foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)

dirs :: [(Int, Int)]
dirs =
    [ (-1,-1), (-1,0), (-1,1)
    , (0,-1),          (0,1)
    , (1,-1),  (1,0),  (1,1)
    ]

count :: [String] -> Int -> Int -> Int
count grid r c =
    length 
    [ ()
    | (dr, dc) <- dirs
    , let r' = r + dr
    , let c' = c + dc
    , r' >= 0, r' < length grid
    , c' >= 0, c' < length (head grid)
    , grid !! r' !! c' == '@'  
    ]

solve :: [String] -> Int
solve grid =
    length 
    [ ()
    | r <- [0 .. length grid -1]
    , c <- [0 .. length (head grid) - 1]
    , grid !! r !! c == '@'
    , count grid r c < 4
    ]

main :: IO ()
main = do
    args <- getArgs
    input <- case args of
        (fn:_) -> readFile fn
        _      -> getContents
    let grid = lines input
    print (solve grid)