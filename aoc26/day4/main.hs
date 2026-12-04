import System.IO (readFile)
import Data.List (lines, group, sort, sortOn, transpose)
import Data.Array (Array, elems)

import Data.List.Split (chunksOf)

import qualified Data.Set as Set


min_len :: String -> Int
min_len s = head [p| p <- [1..(length s)]
                    , let rows = chunksOf p s
                    , let cols = transpose rows
                    , all ((<= 1) . Set.size . Set.fromList . filter (/= '?')) cols
                    ]


solve :: FilePath -> IO ()
solve file = do
    barcodes <- lines <$> readFile file

    --part 1
    putStrLn $ "min seqs:" ++ (show (sum (map min_len barcodes)))
    --part 2
    putStrLn $ "min single seq:" ++ (show (min_len (concat barcodes)))

main :: IO ()
main = do
    solve "input.ex"
    solve "input"
