import System.IO (readFile)
import Data.List (elemIndex, sortBy)
import Data.Array (Array, elems)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)

execute :: String -> String -> Int
execute way [] = 0
execute (cur:way) (c:ss) = execute (drop move way) ss + move+1
        where move = fromMaybe (error ("Invalid character in program <"++show c++">")) (elemIndex c way)

roygbv_sort :: String -> String
roygbv_sort = sortBy (comparing priority)
    where priority c = fromMaybe 0 (elemIndex c "rvbgyo")

solve :: FilePath -> IO ()
solve file = do
    program <- (head . lines)<$> readFile file

    -- not the most efficient way but fun
    let waypoints = cycle "roygbv"
    --part 1
    putStrLn $ "Program moves:" ++ show (execute waypoints program)
    --part 2
    let program_r = roygbv_sort program
    --putStrLn $ show program_r
    putStrLn $ "Program max moves:" ++ show (execute waypoints program_r)
main :: IO ()
main = do
    solve "input.ex1"
    solve "input.ex2"
    solve "input.ex3"
    solve "input"
