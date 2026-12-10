-- Collect the marked coordinates in a set and treat each pair of points as a
-- possible side. Rotate the side vector by 90 degrees and add it to both
-- endpoints to get the other two corners. Filter by the direction of the
-- side so that only one side of each square can contribute to the count.
--
-- On an n by n grid with p marked cells, scanning the grid takes O(n^2).
-- There are O(p^2) pairs, and each requires at most two O(log(p + 1)) set
-- lookups. Including set construction, the time is O(n^2 + p^2 log(p + 1)),
-- and the set stores O(p) coordinates.

import qualified Data.Set as Set

type Vec = (Int, Int)

dis :: Vec -> Vec -> Vec
dis (a1, a2) (b1, b2) = (b1 - a1, b2 - a2)

add :: Vec -> Vec -> Vec
add (a1, a2) (b1, b2) = (a1 + b1, a2 + b2)

perp :: Vec -> Vec
perp (a, b) = (-b, a)

points :: [String] -> [Vec]
points rows = [(x, y) | (y, row) <- zip [0..] rows,
                        (x, c) <- zip [0..] row,
                        c == '#']

pairs :: [Vec] -> [(Vec, Vec)]
pairs [] = []
pairs (x:xs) = [(x, y) | y <- xs] ++ pairs xs

-- Direct each side so that perp points into the square. Exactly one of these
-- sides has dx > 0 and dy >= 0, so each square is counted once.
squares :: [Vec] -> Int
squares [] = 0
squares ps = length [() | (a, b) <- pairs ps,
                          let d@(dx, dy) = dis a b,
                          dx > 0 && dy >= 0,
                          let p = perp d,
                          Set.member (add a p) c,
                          Set.member (add b p) c]
    where c = Set.fromList ps

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (squares (points (lines input)))
