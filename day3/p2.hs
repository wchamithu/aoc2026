module P2New where

import Data.Array (Array, array, (!))
import qualified Data.Array as A
import Data.List
import qualified Data.Set as S
import Data.Set (Set)

inpFile = "input.txt"

type Coord = (Int, Int)

(^+) :: Coord -> Coord -> Coord
(^+) (x1, y1) (x2, y2) = (x1+x2, y1+y2)

(^-) :: Coord -> Coord -> Coord
(^-) (x1, y1) (x2, y2) = (x1-x2, y1-y2)

(^.) :: Coord -> Coord -> Double
(^.) (x1, y1) (x2, y2) = fromIntegral (x1*x2 + y1*y2)

dist :: Coord -> Coord -> Double
dist (x1, y1) (x2, y2) = sqrt . fromIntegral $ ((x1-x2)*(x1-x2) + (y1-y2)*(y1-y2))


main :: IO ()
main = do
  inp <- lines <$> readFile inpFile
  let trees = [(i, j) | i <- [0..(length (inp!!0) - 1)]
                      , j <- [0..(length inp - 1)]
                      , inp !! j !! i == '#']
  let arr = array (0, length inp - 1) 
                  [ ( i
                    , array (0, length (inp!!0) - 1) 
                            (zip [0..] [c == '#' | c <- l]) )
                  | (i, l) <- zip [0..] inp ]

  let treeProd = [(t1, t2) | t1 <- trees, t2  <- trees, t1 < t2]
  print "aaaaaa"
  let isSquare :: (Coord, Coord) -> Bool
      isSquare (c1, c2) = if (c3InBounds && c4InBounds) then (arr ! y4 ! x4 && arr ! y3 ! x3) else False
        where
          s1@(dx1, dy1) = c2 ^- c1
          c4@(x4, y4) = c1 ^+ (-dy1, dx1)
          c3@(x3, y3) = c4 ^+ s1
          leftb = snd $ A.bounds (arr ! 0)
          lowb = snd $ A.bounds arr
          c4InBounds = x4 <= leftb && y4 <= lowb && x4 >= 0 && y4 >= 0
          c3InBounds = x3 <= leftb && y3 <= lowb && x3 >= 0 && y3 >= 0
  print $ (flip (/) 2) . fromIntegral . length . filter isSquare $ treeProd
  where 



