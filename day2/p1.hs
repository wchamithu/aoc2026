module P1 where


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

process :: String -> Int
process (x1:rest@(x2:xs)) = toCol ! x2 - toCol ! x1
                          + 6 * fromBool (toCol ! x2 <= toCol ! x1)
                          + process rest
process _ = 0

main :: IO ()
main = do
  inp <- process <$> ('r':) <$> unwords . words <$> readFile inputFile
  print inp
