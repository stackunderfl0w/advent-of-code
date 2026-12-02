import System.IO (readFile)
import Data.List
import Data.List.Split

import Debug.Trace


get_op:: String -> [Int]-> Int
get_op "*" = foldl (*) 1
get_op "+" = foldl (+) 0

main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"


    let example_lines = lines example_file
    let listOfLines = lines fileContent


    let cells_ex= map ( map (read:: String->Int) . words) (init example_lines)
    let cells= map ( map (read:: String->Int) . words) (init listOfLines)

    let ops_ex= words (last example_lines)
    let ops= words (last listOfLines)

    -- mapM_ print cells_ex

    -- print ops_ex

    let cells_ex_trans= (transpose) cells_ex
    let cells_trans= (transpose) cells

    -- mapM_ print cells_ex_trans

    -- print ((get_op (head ops_ex)) (head cells_ex_trans))

    print $ sum (map (\x-> (get_op (ops_ex!!x)) (cells_ex_trans!!x)) [0..((length ops_ex) -1)])
    print $ sum (map (\x-> (get_op (ops!!x)) (cells_trans!!x)) [0..((length ops) -1)])



--part 2

    mapM_ print example_lines


    let new_cells_ex = map (map (read :: String -> Int)) (splitWhen (all (== ' ')) (transpose (init example_lines)))
    let new_cells = map (map (read :: String -> Int)) (splitWhen (all (== ' ')) (transpose (init listOfLines)))


    print $ sum (map (\x-> (get_op (ops!!x)) (new_cells!!x)) [0..((length ops) -1)])






