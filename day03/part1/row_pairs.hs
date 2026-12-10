-- Use each pair of rows as the top and bottom edges of possible axis-aligned
-- squares. Scan the rows together to find columns marked in both. Two such
-- columns form a square when their separation matches the row distance.
--
-- On an n by n grid, there are O(n^2) row pairs and each check scans at most
-- n columns. The total running time is O(n^3).

-- Find columns marked in both rows and compare them with columns d positions
-- to the right, where d is the distance between the rows.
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
