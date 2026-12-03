module P1 where

import Data.Array (Array, array, (!))
import qualified Data.Array as A
import Data.List (intersect)

inpFile = "input.txt"

travLeft :: Array Int Char -> Int -> Int -> [Int]
travLeft arr from ub = [i | i <- [1..(ub-from)], arr ! (from + i) == '#']

travLower :: Array Int (Array Int Char) -> Int -> Int -> Int -> [Int]
travLower arr from ub x = [i | i <- [1..(ub-from)], arr ! (from + i) ! x == '#']

travDiag :: Array Int (Array Int Char) -> (Int, Int) -> Int -> Int -> [Int]
travDiag arr (x, y) ubleft ublower = [i | 
                                       i <- [1..(min (ubleft - x) (ublower - y))]
                                       , arr ! (y + i) ! (x + i) == '#']

count :: Array Int (Array Int Char) -> (Int, Int) -> Int
count arr pos@(x, y)
  | (leftBound, lowerBound) == pos = 0
  | y == lowerBound = 0
  | x >= leftBound = count arr (0, y+1)
  | arr ! y ! x == '.' = count arr (x+1, y)
  | otherwise = length (travLeft (arr ! y) x leftBound `intersect`
                        travLower arr y lowerBound x `intersect`
                        travDiag arr pos leftBound lowerBound)
                + count arr (x + 1, y)
  where
    leftBound = (snd . A.bounds) (arr ! 0)
    lowerBound = (snd . A.bounds) arr

main :: IO ()
main = do
  inp <- lines <$> readFile inpFile
  let arr = array (0, length inp - 1) 
                  [ ( i
                    , array (0, length (inp!!0) - 1) 
                            (zip [0..] l) )
                  | (i, l) <- zip [0..] inp ]
  let squares = count arr (0, 0)
  print squares

