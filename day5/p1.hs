import Control.Monad.State (State, state)
import Control.Monad (join)
-- import Data.Sequence
import Data.Char (ord, chr)
import Data.List (nub, sort)

inpFile = "input.txt"

data Op = App Int | Mul Int | Div Int | Rep Int Int | Oct | Bksp
            deriving (Show, Eq)
-- data BfsState v = BfsState { seen :: Set v, q :: Seq v } 
--                     deriving (Show)
-- data BFS v a = State (BfsState v) a

replace :: Eq a => a -> a -> [a] -> [a]
replace x y = map (\z -> if (x == z) then y else z)

intToChr :: Int -> Char
intToChr x = chr (x + ord '0')

readOp :: String -> Op
readOp ['[', x, ']'] = App (read @Int [x])
readOp ['[', '*', x, ']'] = Mul (read @Int [x])
readOp ['[', '/', x, ']'] = Div (read @Int [x])
readOp ['[', x, '-', '>', y, ']'] = Rep (read @Int [x]) (read @Int [y])
readOp "[oct]" = Oct
readOp "[bksp]" = Bksp

denaryToOctal :: Int -> String
denaryToOctal 0 = "0"
denaryToOctal 1 = "1"
denaryToOctal x = intToChr (x `mod` 8) : denaryToOctal (x `div` 8)

applyOp :: Op -> (String -> String)
applyOp (App x) =  reverse . (intToChr x:) . reverse 
applyOp (Mul x) = show . (x*) . read
applyOp (Div x) = show . (`div` x) . read
applyOp (Rep x y) = replace (intToChr x) (intToChr y) 
applyOp Oct = show . read @Int . reverse . denaryToOctal . read
applyOp Bksp =  show . (`div` 10) . read

-- findNums :: [Op] -> IO (Set String) -> IO (Set String)
-- findNums ops curr = do 
--   curr' <- curr
--   let next = S.fromList [applyOp op c | op <- ops, c <- S.toList curr']
--   print next
--   if (curr' == next) then curr else (findNums ops (return next))

findNums :: [Op] -> [String] -> [String]
findNums ops curr = nub [applyOp op c | op <- ops, c <- curr]


-- nextNode :: BFS v (Maybe v)
-- nextNode = state popNode
--   where
--     popNode :: (BfsState v) -> (Maybe v, BfsState v)
--     popNode stt@(BfsState seen q) = case q of
--       (xs :|> x) -> (Just x, BfsState seen xs)
--       _ -> (Nothing, stt)

main :: IO ()
main = do
  inp <- map readOp <$> words <$> readFile inpFile
  print $ (nub . sort . map (read @Int) . findNums inp. findNums inp. findNums inp) ["0"]
  print $ sum . nub . map read $ (findNums inp. findNums inp. findNums inp) ["0"]
