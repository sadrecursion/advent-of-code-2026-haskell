-- Row pairs O(n^3)
-- Iterate over pairs of rows and finding shared '#' positions separated by the
-- vertical distance between them.

import System.IO

checkRows :: String -> String -> Int -> Int
checkRows top bottom d =
    length (filter id (zipWith (&&) common (drop d common)))
    where
        common = zipWith (\a b -> a == '#' && b == '#') top bottom

squares :: [String] -> Int
squares [] = 0
squares (x:xs) =
    sum [checkRows x row d | (d, row) <- zip [1..] xs]
    + squares xs

main :: IO ()
main = do
    input <- readFile "input.txt"
    let rows = lines input :: [String]
    print (squares rows)
