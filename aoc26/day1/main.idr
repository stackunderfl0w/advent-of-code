import System
import System.File
import Data.String
import Data.List1

solve : String -> IO ()
solve file = do
  Right input_contents <- readFile file
    | Left err => die (show err)

  let input_nums : List Int =  map cast (lines input_contents)

  let freq_sorted = (map head . sortBy (comparing length) . group . sort) input_nums

  --Part 1
  let result = product (take 3 (reverse freq_sorted))
  putStrLn $ "max3:" ++ show result
  --Part 2
  let result_min = product (take 3 freq_sorted)
  putStrLn $ "min3:" ++ show result_min

main : IO ()
main = do
  solve "input.example"
  solve "input"
