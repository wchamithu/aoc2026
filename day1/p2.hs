module P2 where

import System.IO
import qualified Data.IntMap as M
import Data.List (sortOn)
import Text.XHtml (input)

inputFile = "input.txt"

main :: IO ()
main = do
  inp <- lines <$> readFile inputFile
  let inpInt = map (read @Int) inp
  let mapInt = M.fromListWith (+) (map ((flip (,)) 1) inpInt)
  print (product . map fst . take 3 . sortOn (snd) $ M.toList mapInt)

