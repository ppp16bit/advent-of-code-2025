import System.Environment (getArgs)
import Data.List (foldl', sortOn)
import Data.Maybe (mapMaybe)
import qualified Data.IntMap.Strict as IM

type Point = (Int,Int,Int)
type Edge = (Int,Int,Int)

compSize :: UF -> [Int]
compSize uf =
  IM.elems $
    IM.fromListWith (+)
      [ (root,1)
    | x <- IM.keys (parent uf)
    , let (root,_) = find x uf
    ]

link :: Int -> Int -> UF -> UF
link small big uf =
  uf
    { parent = IM.insert small big (parent uf)
    , sizeUF = IM.insert big
                  (sizeUF uf IM.! big + sizeUF uf IM.! small)
                  (sizeUF uf)
    }

union :: Int -> Int -> UF -> UF
union a b uf =
  let (ra,uf1) = find a uf
      (rb,uf2) = find b uf1
  in if ra == rb
       then uf2
       else
         let sa = sizeUF uf2 IM.! ra
             sb = sizeUF uf2 IM.! rb
         in if sa < sb
             then link ra rb uf2
             else link rb ra uf2

find :: Int -> UF -> (Int,UF)
find x uf =
  let p = parent uf IM.! x
  in if p == x
       then (x,uf)
       else let (r,uf') = find p uf
             in (r,uf' { parent = IM.insert x r (parent uf') })

inituf :: Int -> UF
inituf n =
  UF
    { parent = IM.fromList [(i,i) | i <- [0..n-1]]
    , sizeUF = IM.fromList [(i,1) | i <- [0..n-1]]
    }

dist2 :: Point -> Point -> Int
dist2 (x1,y1,z1) (x2,y2,z2) =
  let dx = x1-x2
      dy = y1-y2
      dz = z1-z2
  in dx*dx + dy*dy + dz*dz
data UF = UF
  { parent :: IM.IntMap Int
  , sizeUF :: IM.IntMap Int
  }

edges :: [(Int,Point)] -> [Edge]
edges xs =
  [ (dist2 p q, i,j)
  | (i,p) <- xs
  , (j,q) <- xs
  , i < j
  ]

split :: Char -> String  -> [String]
split _ [] = []
split c s = 
  let (a,b) = break (==c) s
  in a : case b of
           []     -> []
           (_:xs) -> split c xs

parse :: String -> Maybe Point
parse s =
  case map read (split ',' s) of
    [x,y,z] -> Just (x,y,z)
    _       -> Nothing

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents 
  let points = mapMaybe parse (lines input)
      indexed = zip [0..] points
      edgess = edges indexed
      sorted = sortOn (\(d,_,_) -> d) edgess
      uf0 = inituf (length points)
      ufFinal = foldl' (\uf (_,a,b) -> union a b uf)
                       uf0
                       (take 1000 sorted)
      comps = compSize ufFinal
      top3 = take 3 (reverse (sortOn id comps))
  print (product top3)
