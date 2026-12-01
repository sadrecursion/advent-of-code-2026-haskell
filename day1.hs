import System.IO
import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

main :: IO ()
main = do
    input <- readFile "day1_input.txt"
    let numbers = map read (lines input) :: [Int]
    let frequencies = map (\g -> (head g, length g)) (group (sort numbers))

    let most = take 3 (sortOn (Down . snd) frequencies)
    let result = product (map fst most)
    print result

    let least = take 3 (sortOn snd frequencies)
    let result = product (map fst least)
    print result
