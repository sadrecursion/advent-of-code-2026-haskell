-- Generalization of the product of Hadamard.

import Data.Bits
import Data.List (foldl', zip4)

rowBits :: String -> Integer
rowBits = foldl' step 0
    where step acc c = shiftL acc 1 .|. (if c == '#' then 1 else 0)

matrixBits :: String -> [Integer]
matrixBits = map rowBits . lines

checkOrientation :: [Integer] -> Int -> Int -> Int
checkOrientation rows a b =
    sum [popCount (shiftR rA a
                   .&. rB
                   .&. shiftR rC (a + b)
                   .&. shiftR rD b)
        | (rA, rB, rC, rD) <- relevantRows]
    where
        relevantRows = zip4 rows
                            (drop b rows)
                            (drop a rows)
                            (drop (a + b) rows)

squares :: [Integer] -> Int
squares rows = sum [checkOrientation rows a b
                   | a <- [1..n-1],
                     b <- [0..n-a-1]]
    where n = length rows

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (squares (matrixBits input))
