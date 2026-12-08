inpFile = "test.txt"

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn sep = foldr (\x ysss@(ys:yss) -> if (x == sep) then []:ysss else (x:ys):yss) [[]]

expand :: String -> Int -> String
expand curr n =  curr ++ drop (length curr) (expand (curr ++ (reverse . take n . drop (n-1) $ curr)) (n+1))

main :: IO ()
main = do [[_, seed'],[_, start'],[_, l']] <- map (splitOn ':') <$> lines <$> readFile inpFile
          let seed = unwords . words $ seed'
          let start = read @Int start'
          let l = read @Int l' 
          print $ take l . drop (start-1) $ expand seed 1
