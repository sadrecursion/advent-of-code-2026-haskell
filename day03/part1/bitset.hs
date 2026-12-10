-- Encode each row as an Integer bit mask, with one set bit per marked column.
-- For each pair of rows, intersect their masks to find the shared columns.
-- Compare that mask with a shifted copy to test all possible left and right
-- edges at the required distance in one set of bit operations.
--
-- On an n by n grid, let W be the number of machine words in an n-bit mask.
-- Each of the O(n^2) row pairs costs O(W) to check. Building the masks one bit
-- at a time also costs O(n^2 W), so the total is O(n^2 W). When a row fits
-- in one machine word, this reduces to O(n^2).

import Data.Bits
import Data.List (foldl')

-- The rightmost column is stored in the least significant bit.
rowBits :: String -> Integer
rowBits = foldl' step 0
    where step acc c = shiftL acc 1 .|. (if c == '#' then 1 else 0)

matrixBits :: String -> [Integer]
matrixBits = map rowBits . lines

-- Intersect the rows to find columns marked in both. Shifting that mask by d
-- lines up columns one side length apart, so each surviving bit is a square.
checkRows :: Integer -> Integer -> Int -> Int
checkRows a b d = popCount (common .&. shiftR common d)
    where common = a .&. b

squares :: [Integer] -> Int
squares [] = 0
squares (x:xs) = sum [checkRows x row d | (d, row) <- zip [1..] xs] + squares xs

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (squares (matrixBits input))
