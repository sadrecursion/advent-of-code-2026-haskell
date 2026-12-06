-- Rotated squares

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
