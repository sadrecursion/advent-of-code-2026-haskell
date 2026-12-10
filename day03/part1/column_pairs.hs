-- Use each row as the top edge of possible axis-aligned squares. Pair up its
-- marked columns and use their horizontal distance as the side length. That
-- distance identifies the only bottom row to check at those same columns.
--
-- On an n by n grid, there are O(n^3) candidate pairs in the worst case.
-- Each check takes O(n) because length and indexing traverse linked lists,
-- so the worst-case running time is O(n^4).

import Data.List (elemIndices)

rowIndices :: String -> [Int]
rowIndices = elemIndices '#'

rowDiff :: [Int] -> [(Int, Int)]
rowDiff [] = []
rowDiff (x:xs) = [(x, y) | y <- xs] ++ (rowDiff xs)

-- The first remaining row is already one row below the top edge, so a square
-- with side length b - a has its bottom edge at index b - a - 1.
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
