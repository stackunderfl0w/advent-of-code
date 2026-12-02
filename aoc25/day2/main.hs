import System.IO (readFile)
import Data.List (lines)

import Data.List.Split

import Debug.Trace

chunkify :: Int -> String -> [String]
chunkify _ [] = []
chunkify n xs
  | n <= 0    = error "Chunk size must be positive"
  | otherwise = take n xs : chunkify n (drop n xs)


invalid:: Int -> Bool
invalid x = ls==rs
        where
            (ls,rs) = splitAt (length s `div` 2) s
            s= show x

invalid2:: Int -> Bool
invalid2 x = any (==True) (map (\l->(\(c:cs)-> all (==c) cs) (chunkify l s)) [1..((length s)-1)])
        where s=show x


-- invalid_in_range :: [Int] -> Int
-- invalid_in_range (l:r:[]) = (sum . map (fromEnum . invalid)) [l..r]


invalid_in_range :: [Int] -> Int
invalid_in_range (l:r:[]) = (sum . map (\x -> if invalid x then x else 0)) [l..r]


invalid2_in_range :: [Int] -> Int
-- invalid2_in_range (l:r:[]) = (sum . map (\x -> if invalid2 x then trace(show x)x else 0)) [l..r]
invalid2_in_range (l:r:[]) = (sum . map (\x -> if invalid2 x then x else 0)) [l..r]


main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let ex_ranges_str = splitOn "," example_file
    let ranges_str = splitOn "," fileContent

    mapM_ putStrLn ex_ranges_str


    let ex_ranges = map ( map (read:: String->Int) . splitOn "-") ex_ranges_str
    let ranges = map ( map (read:: String->Int) . splitOn "-") ranges_str

    -- Print each line (for demonstration)
    mapM_ putStrLn (map show ex_ranges)

    mapM_ putStrLn$ map (\x->show (x,invalid_in_range x))  ex_ranges


    putStrLn $ (show . sum . map invalid_in_range)  ex_ranges
    putStrLn $ (show . sum . map invalid_in_range)  ranges


    mapM_ putStrLn$ map (\x->show (x,invalid2_in_range x))  ex_ranges

    putStrLn $ (show . sum . map invalid2_in_range)  ex_ranges
    putStrLn $ (show . sum . map invalid2_in_range)  ranges

    -- putStrLn . show $ count_of_zeros example_lines 50
    -- putStrLn . show $ count_of_zeros_crossed example_lines 50
