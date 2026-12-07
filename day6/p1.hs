import qualified Data.Map as M
import Data.Map (Map, (!))
import qualified Data.IntSet as S
import Data.IntSet (IntSet)
import Data.List (intersect)
import Data.Sequence (Seq)
import qualified Data.Sequence as Sq
import GHC.Exts.Heap (GenClosure(queue))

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
          let lights = M.keys inp
          let corners = M.keys . M.filter ((== 2) . S.size) $ inp
          let minCornerDist = minimum [distFromTo inp corner1 corner2 | corner1 <- corners, corner2 <- corners, corner1 /= corner2]
          let cornerDists = [[(light, distFromTo inp corner light) | light <- lights] | corner <- corners]
          print $ take 1 (foldr1 intersect cornerDists)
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

            

