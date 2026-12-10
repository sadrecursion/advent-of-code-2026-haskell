import Data.List (sortOn)

waypoints :: String
waypoints = "roygbv"

index :: Char -> Int
index 'r' = 0
index 'o' = 1
index 'y' = 2
index 'g' = 3
index 'b' = 4
index 'v' = 5

-- Calculate the total distance travelled, starting at waypoint 'r'.
program :: String -> Int
program xs = sum (zipWith step ('r':ys) ys)
    where
        -- Keep only valid waypoints.
        ys :: String
        ys = filter (`elem` waypoints) xs

        -- Calculate the forward distance between two waypoints on a circular
        -- path of length 6. Identical waypoints require a full lap.
        step :: Char -> Char -> Int
        step a b = mod (index b - index a - 1) 6 + 1

-- Rearrange the waypoints in reverse circular order.
rearrange :: String -> String
rearrange xs = sortOn reverseIndex (filter (`elem` waypoints) xs)
    where
        -- Reverse the circular indices while keeping index 0 fixed.
        reverseIndex :: Char -> Int
        reverseIndex c = mod (negate (index c)) 6

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (program input)
    print (program (rearrange input))
