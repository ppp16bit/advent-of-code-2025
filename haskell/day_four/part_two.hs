import System.Environment (getArgs)

dirs :: [(Int, Int)]
dirs =
  [ (-1,-1), (-1,0), (-1,1)
  , ( 0,-1),         ( 0,1)
  , ( 1,-1), ( 1,0), ( 1,1)
  ]

countAdj :: [String] -> Int -> Int -> Int
countAdj grid r c =
  length
    [ ()
    | (dr, dc) <- dirs
    , let r' = r + dr
    , let c' = c + dc
    , r' >= 0, r' < length grid
    , c' >= 0, c' < length (head grid)
    , grid !! r' !! c' == '@'
    ]

removeStep :: [String] -> ([String], Int)
removeStep grid =
  let h = length grid
      w = length (head grid)
      toRemove =
        [ (r, c)
        | r <- [0 .. h-1]
        , c <- [0 .. w-1]
        , grid !! r !! c == '@'
        , countAdj grid r c < 4
        ]
      removedCount = length toRemove
      newGrid =
        [ [ if (r,c) `elem` toRemove then '.' else grid !! r !! c
          | c <- [0..w-1] ]
        | r <- [0..h-1]
        ]
  in (newGrid, removedCount)

solve :: [String] -> Int
solve grid = go grid 0
  where
    go g acc =
      let (g', removed) = removeStep g
      in if removed == 0
           then acc
           else go g' (acc + removed)

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let grid = lines input
  print (solve grid)