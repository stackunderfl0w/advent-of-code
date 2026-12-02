import System.IO (readFile)
import Data.List
import Data.List.Split

import Data.Ord (comparing)

import Debug.Trace


in_range :: Int -> [Int] -> Bool
in_range x (l:r:[]) =  (x>=l) && (x<=r)

anyinrange:: [[Int]] -> Int -> Bool
anyinrange rs x = any (==True) ( (map (in_range x) rs))


overlap:: [Int]->[Int]->[Int]
overlap l r= [max (l!!0) (r!!0), min (l!!1) (r!!1)]

combined:: [Int]->[Int]->[Int]
combined l r= [min (l!!0) (r!!0), max (l!!1) (r!!1)]



combinedranges2::[[Int]] -> [[Int]]
combinedranges2 []=[]
combinedranges2 [x]=[x]
combinedranges2 (x:y:xs) = if ((x!!1)>=(y!!0)) then combinedranges2 ([x!!0, maximum [(x!!1), (y!!1)]] : xs) else x: (combinedranges2 (y:xs))

combinedranges::[[Int]] -> [[Int]]
combinedranges rs= combinedranges2 $ sortBy (\xs ys -> compare (head xs) (head ys)) rs


main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    let sepline_ex = (\(Just x) -> x) (elemIndex "" example_lines)
    let sepline = (\(Just x) -> x) (elemIndex "" listOfLines)

    let ranges_ex=map ( map (read:: String->Int) . splitOn "-") (take sepline_ex example_lines)
    let ranges=map ( map (read:: String->Int) . splitOn "-") (take sepline listOfLines)

    let dates_ex= map (read:: String->Int) (drop (sepline_ex+1) example_lines)
    let dates= map (read:: String->Int) (drop (sepline+1) listOfLines)

    mapM_ print ranges_ex
    mapM_ print dates_ex

    mapM_ print $ sortBy (comparing (\x-> x!!0)) ranges_ex


    print (sum(map fromEnum (map (anyinrange ranges_ex) dates_ex)))
    print (sum(map fromEnum (map (anyinrange ranges) dates)))

    mapM_ print $ combinedranges2 ranges_ex
    -- mapM_ print $ combinedranges2 ranges

    print $ sum (map (\x-> 1+(x!!1) - (x!!0))  (combinedranges ranges_ex))
    print $ sum (map (\x-> 1+(x!!1) - (x!!0))  (combinedranges ranges))

    -- print (sum(map fromEnum (map (anyinrange ranges_ex) [0 .. maximum (map (!!1) ranges_ex)])))
    -- print (sum(map fromEnum (map (anyinrange ranges) [minimum (map (!!0) ranges) .. maximum (map (!!1) ranges)])))
