inpFile = "input.txt"

data Instr = At String Int Int 
           | From { from :: String, to :: String, dx :: Int, dy :: Int }
           | Half String String String
             deriving (Show, Eq)

readInstruction :: [String] -> Instr
readInstruction [label, "is", "at", loc] = At label x y
  where (x, y) = read @(Int, Int) ("(" ++ loc ++ ")")
readInstruction [to, "is", vec, "from", from] = From from to dx dy
  where 
    vec' = "(" ++ filter (not . (== '+')) vec ++ ")"
    (dx, dy) = read @(Int, Int) vec'
readInstruction [label, "is", "between", a, "and", b] = Half label a b

resolve :: [Instr] -> String -> (Int, Int)
resolve instrs label = case instr of
  (At label x y) -> (x, y)
  Half label x y -> let (x1, y1) = resolve instrs x in 
                      let (x2, y2) = resolve instrs y in 
                        ((x1+x2) `div` 2, (y1 + y2) `div` 2)
  x -> let (x1, y1) = resolve instrs (from x) in (x1 + dx x, y1 + dy x)
  where 
    instr = head . filter filterHelper $ instrs
    filterHelper (At x _ _) = x == label
    filterHelper (Half x _ _) = x == label
    filterHelper (From _ x _ _) = x == label

main :: IO ()
main = do inp <- map readInstruction <$> map words <$> lines <$> readFile inpFile
          print $ resolve inp "SHOVEL"
