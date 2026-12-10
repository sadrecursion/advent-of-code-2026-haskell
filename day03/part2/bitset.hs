-- Encode each row as an Integer bit mask. The two components of a side
-- determine the square's size and orientation, as well as all four corner
-- offsets. For each possible vertical placement, shift the corner row masks
-- so that their intersection marks every valid horizontal placement at once.
--
-- On an n by n grid, let W be the number of machine words in an n-bit mask.
-- There are O(n^2) choices of side components. For each, the row lists take
-- O(n) time to align and there are at most n vertical placements. Each
-- placement takes O(W) for the shifts, intersections, and bit count. Building
-- the masks costs O(n^2 W), so the total running time is O(n^3 W).

import Data.Bits
import Data.List (foldl', zip4)

-- The rightmost column is stored in the least significant bit.
rowBits :: String -> Integer
rowBits = foldl' step 0
    where step acc c = shiftL acc 1 .|. (if c == '#' then 1 else 0)

matrixBits :: String -> [Integer]
matrixBits = map rowBits . lines

-- The corner offsets (column, row) from the bounding box origin are
-- (a, 0), (0, b), (a + b, a), and (b, a + b). Align their bits with
-- the leftmost corner so each surviving bit is a square.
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

-- Follow the side from (a, 0) to (a + b, a), going down by a and right by b.
-- The case b = 0 covers axis-aligned squares. The total vertical span is a + b.
squares :: [Integer] -> Int
squares rows = sum [checkOrientation rows a b
                   | a <- [1..n-1],
                     b <- [0..n-a-1]]
    where n = length rows

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (squares (matrixBits input))
