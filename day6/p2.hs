import qualified Data.Map as M
import Data.Map (Map, (!))
import qualified Data.IntSet as S
import Data.IntSet (IntSet)
import Data.List (intersect)
import Data.Sequence (Seq)
import qualified Data.Sequence as Sq

inpFile = "input.txt"

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn sep = foldr 
                (\x yys@(y:ys) -> if (x == sep) then []:yys else (x:y):ys ) 
                [[]]

main :: IO ()
main = do inp <- buildAdjList 
                 <$> findConns 
                 <$> map (splitOn '-') 
                 <$> lines 
                 <$> readFile inpFile
          -- Get list of lights
          let lights = M.keys inp
          
          -- Find radii of circles
          let r1 = distFromTo inp 1 2026
          let r2 = distFromTo inp 2 2026
          let r3 = distFromTo inp 3 2026

          -- Find circles
          let c1 = [(x, y) | x <- [47-r1-10..47+r1+10], y <- [30-r1-10..30+r1+10], abs (x-47) + abs(y-30) == r1]
          let c2 = [(x, y) | x <- [29-r2-10..29+r1+10], y <- [59-r2-10..59+r2+10], abs (x-29) + abs(y-59) == r2]
          let c3 = [(x, y) | x <- [56-r3-10..56+r3+10], y <- [35-r3-10..35+r3+10], abs (x-56) + abs(y-35) == r3]
          
          print $ take 1 $ c1 `intersect` c2 `intersect` c3
  where
    findConns :: [[String]] -> [(Int, [Int])]
    findConns = map findConn
      where
        findConn :: [String] -> (Int, [Int])
        findConn (from:to:[]) = (read from, map (read @Int) (splitOn ',' to))

    buildAdjList :: [(Int, [Int])] -> Map Int (IntSet)
    buildAdjList ((from, (to:tos)):rest) = M.insertWith (S.union) to (S.singleton from) m'
      where m' = M.insertWith (S.union) from (S.singleton to) (buildAdjList ((from, tos):rest))
    buildAdjList ((from, []):rest) = buildAdjList rest
    buildAdjList [] = M.empty

    distFromTo :: Map Int (IntSet) -> Int -> Int -> Int
    distFromTo g from to = go S.empty (Sq.singleton (from, 0))
      where go :: IntSet -> Seq (Int, Int) -> Int 
            go seen (rest Sq.:|> v)
              | (fst v) == to = snd v
              | (fst v) `S.member` seen = go seen rest
              | otherwise = go seen' q
              where 
                -- Find unvisited neighbours
                neighbours = S.filter (not . (`S.member` seen)) (g M.! fst v)
                -- Mark node as visited
                seen' = S.insert (fst v) seen
                -- Add them to queue
                q = foldr (Sq.:<|) rest [(w, snd v + 1) | w <- S.toList neighbours]

            

