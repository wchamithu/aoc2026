module P2 where

import System.IO
import Text.Read (readMaybe)
import Data.Maybe (catMaybes)
import qualified Data.IntMap as M
import Data.List (sortOn)
import Text.XHtml (input)

inputFile = "input.txt"

main :: IO ()
main = do
  inp <- splitOn '\n' <$> readFile inputFile
  let inpInt = catMaybes $ map (readMaybe @Int) inp
  let mapInt = M.fromListWith (+) (map ((flip (,)) 1) inpInt)
  print (product . map fst . take 3 . sortOn (snd) $ M.toList mapInt)


splitOn :: Eq a => a -> [a] -> [[a]]
splitOn sep = foldr (\x acc@(first:rest) 
                       -> if (x == sep) then []:acc else (x:first):rest) [[]]

