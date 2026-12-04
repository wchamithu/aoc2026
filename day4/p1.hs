module P1 where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Bool (bool)
import Data.List

newtype Barcode = B String

instance Eq Barcode where
  (==) :: Barcode -> Barcode -> Bool
  (==) (B x) (B y) = and $ zipWith (\x1 y1 -> x1 == '?' 
                                     || y1 == '?' 
                                     || x1 == y1) x y

countLegible :: Barcode -> Int
countLegible (B x) = sum $ map (bool 0 1 . (/= '?')) (nub x)

legibles :: Barcode -> [(Int, Char)]
legibles (B x) = [l | l@(_, c) <- zip [0..] x, c /= '?']

modLegibles :: Barcode -> [Int]
modLegibles barcode@(B x)
  | otherwise =  map fst $ dropWhile (hasOverlap . snd) [(i, map (map (`mod` i)) legs) | i <- [n'..length x]]
    where 
      n = countLegible barcode
      n' = if (n == 0) then 1 else n
      legs = map (map fst) . groupBy (\x y -> snd x == snd y) . sortOn snd . legibles $ barcode

hasOverlap :: Ord a => [[a]] -> Bool
hasOverlap = go S.empty 
   where
     go _ [] = False
     go seen (xs:xss)
       | any  (`S.member` seen) xs = True
       | otherwise = go (seen `S.union` S.fromList xs) xss

inpFile = "test.txt"

main :: IO  ()
main = do
  inp <- sum <$> concatMap (take 1) <$> map modLegibles <$> map B <$> lines <$> readFile inpFile
  print inp
