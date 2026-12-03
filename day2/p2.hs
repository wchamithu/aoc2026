module P1 where

import Data.List (sortOn)
import Data.Map (Map, (!))
import qualified Data.Map as M

inputFile = "input.txt"

toCol :: Map Char Int 
toCol = M.fromList [ ('r', 0)
                   , ('o', 1)
                   , ('y', 2)
                   , ('g', 3)
                   , ('b', 4)
                   , ('v', 5) ]

fromBool :: Bool -> Int
fromBool True = 1
fromBool False = 0

dist :: String -> Int
dist (x1:rest@(x2:xs)) = toCol ! x2 - toCol ! x1
                          + 6 * fromBool (toCol ! x2 <= toCol ! x1)
                          + dist rest
dist _ = 0

shortestPath :: String -> String -> String
shortestPath path [x] = reverse (x:path)
shortestPath path@(x:_) ys = shortestPath (next:path) rest
  where (next:rest) = sortOn (negate . dist . (([x] ++) . (:[]))) ys

main :: IO ()
main = do
  inp <- shortestPath "r" <$> unwords . words <$> readFile inputFile
  print inp >> print (dist inp)
