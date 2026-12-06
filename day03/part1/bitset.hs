-- Using the product of Hadamard.

import Data.Bits
import Data.List (foldl')

rowBits :: String -> Integer
rowBits = foldl' step 0
    where step acc c = shiftL acc 1 .|. (if c == '#' then 1 else 0)

matrixBits :: String -> [Integer]
matrixBits = map rowBits . lines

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
