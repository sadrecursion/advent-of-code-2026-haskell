import System.IO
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

program :: String -> Int
program xs = sum (zipWith step ('r':ys) ys)
    where
        ys :: String
        ys = filter (`elem` waypoints) xs

        step :: Char -> Char -> Int
        step a b = mod (index b - index a - 1) 6 + 1

rearrange :: String -> String
rearrange xs = sortOn reverseIndex (filter (`elem` waypoints) xs)
    where
        reverseIndex :: Char -> Int
        reverseIndex c = mod (negate (index c)) 6

main :: IO ()
main = do
    input <- readFile "input.txt"
    print (program input)
    print (program (rearrange input))
