-- Column pairs O(n^4).
-- Iterate over pairs of columns and finding shared '#' positions separated by
-- the horizontal distance between them.

import System.IO
import Data.List (elemIndices)

rowIndices :: String -> [Int]
rowIndices = elemIndices '#'

rowDiff :: [Int] -> [(Int, Int)]
rowDiff [] = []
rowDiff (x:xs) = [(x, y) | y <- xs] ++ (rowDiff xs)

-- It is necessary to substract 1 from b - a because xs has one row less, which
-- is the first one.
checkPair :: [String] -> (Int, Int) -> Bool
checkPair s (a, b)
    | b - a <= length s = (row !! a) == '#' && (row !! b) == '#'
    | otherwise = False
    where row = s !! (b - a - 1)

checkRow :: [String] -> [(Int, Int)] -> Int
checkRow s = length . filter (checkPair s)

squares :: [String] -> Int
squares [] = 0
squares (x:xs) = (checkRow xs pairs) + (squares xs)
    where pairs = rowDiff (rowIndices x)

main :: IO ()
main = do
    input <- readFile "input.txt"
    let rows = lines input :: [String]
    print (squares rows)
