import System.IO (readFile)
import Data.List (lines)


movement_to_int :: String-> Int
movement_to_int ('R':ss) = read ss :: Int
movement_to_int ('L':ss) = 0 - read ss :: Int

count_of_zeros :: [String] -> Int -> Int
count_of_zeros [] x=0
count_of_zeros (s:ss) x = (count_of_zeros ss norm_x )+ (fromEnum (norm_x==0))
                where 
                    norm_x = ((new_x +100) `mod` 100)
                    new_x = (x+movement_to_int s)

times_crossed:: Int -> Int -> Int
times_crossed start end = (abs(end)) `div` 100 + fromEnum((end==0) || (start*end<0))


count_of_zeros_crossed :: [String] -> Int -> Int
count_of_zeros_crossed [] x=0
count_of_zeros_crossed (s:ss) x = (count_of_zeros_crossed ss norm_x )+ (times_crossed x new_x)
                where 
                    norm_x = ((new_x +100) `mod` 100)
                    new_x = (x+movement_to_int s)


main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    -- Print each line (for demonstration)
    -- mapM_ putStrLn listOfLines
    mapM_ putStrLn $ map (\x -> show(movement_to_int x,x)) listOfLines
    putStrLn . show $ count_of_zeros example_lines 50
    putStrLn . show $ count_of_zeros_crossed example_lines 50

    putStrLn . show $ count_of_zeros listOfLines 50
    putStrLn . show $ count_of_zeros_crossed listOfLines 50

