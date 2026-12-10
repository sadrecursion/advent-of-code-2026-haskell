import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

main :: IO ()
main = do
    input <- readFile "input.txt"
    let numbers = map read (lines input) :: [Int]

    -- Order the numbers in descending order and group the consecutive ones.
    -- For each group, produce (number, frequency) pairs.
    let frequencies = [(head g, length g) | g <- group (sort numbers)]

    -- Order the pairs by frequency in descending order.
    let most = take 3 (sortOn (Down . snd) frequencies)
    print (product (map fst most))

    -- Order the pairs by frequency in ascending order.
    let least = take 3 (sortOn snd frequencies)
    print (product (map fst least))
