import System.IO (readFile)
import Data.List (lines)

import Debug.Trace

max_digit:: String -> Int
max_digit s= read [maximum s]::Int

joltage::String -> Int
joltage s= maximum( map (\x-> (read [s!!x,maximum (drop (x+1) s)] ::Int)) [0..((length s)-2)])


remove :: Int -> [a] -> [a]
remove _ [] = []
remove 0 (x:xs) = xs
remove n (x:xs) = x : remove (n-1) (xs)


update_joltage12::String -> Char -> String
update_joltage12 str s = show $ maximum( map (\x-> read (remove x (str++[s]))::Int ) [0..12])


joltage12::String -> Int
joltage12 s = read (foldl update_joltage12 (take 12 s) (drop 12 s)) :: Int



main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    -- Print each line (for demonstration)
    -- mapM_ putStrLn listOfLines
    mapM_ putStrLn $ map (\x -> show(x, joltage x)) example_lines

    putStrLn $ show (sum (map joltage example_lines))
    putStrLn $ show (sum (map joltage listOfLines))

    mapM_ putStrLn $ map (\x -> show(x, joltage12 x)) example_lines


    putStrLn $ show (sum (map joltage12 example_lines))
    putStrLn $ show (sum (map joltage12 listOfLines))
