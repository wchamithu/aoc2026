module P1 where

import System.IO
import qualified Data.IntMap as M
import Data.IntMap (fromListWith)
import Data.List (sortOn)

inputFile = "input.txt"

main :: IO ()
main = do
  inp <- lines <$> readFile inputFile
  let inpInt = map (read @Int) inp
  let mapInt = fromListWith (+) (map ((flip (,)) 1) inpInt)
  print $ (product . map fst . take 3 . sortOn (negate . snd) . M.toList) mapInt


