import System.IO

index :: Char -> Int
index 'r' = 0
index 'o' = 1
index 'y' = 2
index 'g' = 3
index 'b' = 4
index 'v' = 5

step :: Char -> Char -> Int
step a b = mod (index b - index a - 1) 6 + 1

program :: String -> Int
program xs = sum (zipWith step ('r':ys) ys)
    where ys = filter (`elem` "roygbv") xs

main :: IO ()
main = do
    input <- readFile "day2_input.txt"
    let result = program input
    print result
