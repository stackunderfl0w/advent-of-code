import System.IO (readFile)
import Data.List (lines, group, sort, sortOn)
import Data.Array (Array, elems)


solve :: FilePath -> IO ()
solve file = do
    input_contents <- readFile file

    let input_nums = map read (lines input_contents) :: [Int]

    let freq_sorted = map head $ (sortOn length . group . sort) input_nums
    --putStrLn $ show freq_sorted

    --part 1
    let result= product (take 3 (reverse freq_sorted))
    putStrLn $ "max3:" ++ show result
    --part 2
    let result_min= product (take 3 freq_sorted)
    putStrLn $ "min3:" ++ show result_min

main :: IO ()
main = do
    solve "input.example"
    solve "input"
