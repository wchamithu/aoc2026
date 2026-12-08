inpFile = "input.txt"

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn sep = foldr (\x ysss@(ys:yss) -> if (x == sep) then []:ysss else (x:ys):yss) [[]]

expand :: String -> Int -> String
expand curr n =  curr ++ drop (length curr) (expand (curr ++ (reverse . take n . drop (n-1) $ curr)) (n+1))

findI :: Int -> String -> Char
findI i seed
  | i > l = findI posFrom seed
  | otherwise = seed !! (i - 1)
  where
    l = length seed
    n = ceiling $ (-1.0 + sqrt (fromIntegral (1 - 8*(l-i))))/2.0
    bigl = l + (n*(n+1) `div` 2)
    posWithin = i - (bigl - n)
    posFrom =  2*n - posWithin
    

main :: IO ()
main = do [[_, seed'],[_, start'],[_, l']] <- map (splitOn ':') <$> lines <$> readFile inpFile
          let seed = unwords . words $ seed'
          let start = read @Int start' + 100000000000000
          let l = read @Int l' 
          print $ map (uncurry findI) $ zip [start..start+l-1] (repeat seed)
