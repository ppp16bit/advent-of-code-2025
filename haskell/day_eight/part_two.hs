import System.Environment (getArgs)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import qualified Data.IntMap.Strict as IM

type Point = (Int,Int,Int)
type Edge  = (Int,Int,Int)
data UF = UF
  { parent :: IM.IntMap Int
  , sizeUF :: IM.IntMap Int
  , comps  :: Int
  }

link :: Int -> Int -> UF -> UF
link small big uf =
  uf
    { parent = IM.insert small big (parent uf)
    , sizeUF = IM.insert big
                  (sizeUF uf IM.! big + sizeUF uf IM.! small)
                  (sizeUF uf)
    , comps = comps uf - 1
    }

union :: Int -> Int -> UF -> (Bool,UF)
union a b uf =
  let (ra,uf1) = find a uf
      (rb,uf2) = find b uf1
  in if ra == rb
       then (False,uf2)
       else
         let sa = sizeUF uf2 IM.! ra
             sb = sizeUF uf2 IM.! rb
         in if sa < sb
              then (True,link ra rb uf2)
              else (True,link rb ra uf2)

find :: Int -> UF -> (Int,UF)
find x uf =
  let p = parent uf IM.! x
  in if p == x
       then (x,uf)
       else
         let (r,uf') = find p uf
         in (r,uf' { parent = IM.insert x r (parent uf') })

inituf :: Int -> UF
inituf n =
  UF
    { parent = IM.fromList [(i,i) | i <- [0..n-1]]
    , sizeUF = IM.fromList [(i,1) | i <- [0..n-1]]
    , comps  = n
    }

dist2 :: Point -> Point -> Int
dist2 (x1,y1,z1) (x2,y2,z2) =
  let dx = x1-x2
      dy = y1-y2
      dz = z1-z2
  in dx*dx + dy*dy + dz*dz

edges :: [(Int,Point)] -> [Edge]
edges xs =
  [ (dist2 p q, i, j)
  | (i,p) <- xs
  , (j,q) <- xs
  , i < j
  ]

split :: Char -> String -> [String]
split _ [] = []
split c s =
  let (a,b) = break (==c) s
  in a : case b of
           []    -> []
           _:t   -> split c t

parse :: String -> Maybe Point
parse s =
  case map read (split ',' s) of
    [x,y,z] -> Just (x,y,z)
    _       -> Nothing

kruskal :: [Edge] -> UF -> (Edge,UF)
kruskal (e@(_,a,b):es) uf
  | comps uf == 1 = (e,uf)
  | otherwise =
      let (merged,uf') = union a b uf
      in if merged
           then if comps uf' == 1
                  then (e,uf')
                  else kruskal es uf'
           else kruskal es uf
kruskal [] _ = error ":<"

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  let points   = mapMaybe parse (lines input)
      indexed = zip [0..] points
      es      = sortOn (\(d,_,_) -> d) (edges indexed)
      uf0     = inituf (length points)
      ((_,a,b),_) = kruskal es uf0
      (xa,_,_) = points !! a
      (xb,_,_) = points !! b
  print (xa * xb)
