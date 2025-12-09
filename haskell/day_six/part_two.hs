import Data.List (transpose, foldl')
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)
import Data.Char (isDigit)

padLines :: [String] -> [String]
padLines ls =
  let w = maximum (map length ls)
  in map (\s -> s ++ replicate (w - length s) ' ') ls

splitColumnBlocks :: [String] -> [[String]]
splitColumnBlocks cols = reverse (finish cur blocks)
  where
    (cur, blocks) = foldl' step ([], []) cols
    step (curAcc, blks) col
      | all (== ' ') col = ([], finish curAcc blks)
      | otherwise        = (col : curAcc, blks)
    finish [] blks = blks
    finish cur blks = reverse cur : blks

buildNumberFromColumn :: String -> Maybe Integer
buildNumberFromColumn col =
  let chars = filter isDigit col
  in if null chars then Nothing else Just (read chars)

findOperator :: [String] -> Maybe Char
findOperator block =
  let h = length (head block)
      bottomChars = map (\col -> col !! (h - 1)) block
  in case filter (`elem` "+*") bottomChars of
       (c:_) -> Just c
       []    -> Nothing

evalBlock :: [String] -> Maybe Integer
evalBlock block
  | null block = Nothing
  | otherwise =
      case findOperator block of
        Nothing -> Nothing
        Just op ->
          let h = length (head block)
              cols = block
              nums = mapMaybe (buildNumberFromColumn . take (h-1)) cols
          in case op of
               '+' -> Just (sum nums)
               '*' -> Just (foldl' (*) 1 nums)
               _   -> Nothing

solve :: String -> Integer
solve input =
  let ls = lines input
      rows = padLines ls
      cols = transpose rows
      blocks = splitColumnBlocks cols
      vals = mapMaybe evalBlock blocks
  in sum vals

main :: IO ()
main = do
  args <- getArgs
  input <- case args of
    (fn:_) -> readFile fn
    _      -> getContents
  print (solve input)