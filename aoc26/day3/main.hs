import System.IO (readFile)
import Data.List (lines, group, sort, sortOn)
import Data.Array (Array, elems)

import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet


solve :: FilePath -> IO ()
solve file = do
    input_lines  <- lines <$> readFile file

    let tree_positions = [ (x,y) |
                            (y,row) <- zip [0..] input_lines, --generate list of tagged rows
                            (x,c) <- zip [0..] row,           --generate list of tagged points from row
                            c=='#'                            --filter by tree
                            ] :: [(Int, Int)]

    let tree_set = HashSet.fromList tree_positions
    --could be heavily optimized but eh. Kept to show growth
    --part 1
    putStrLn $ ("total squares:" ++) $ show $ sum [if (HashSet.member c tree_set && HashSet.member d tree_set) then 1 else 0|
                                        a<-tree_positions,
                                        b<-tree_positions,
                                        let c = (fst a, snd b),
                                        let d = (fst b, snd a),
                                        (fst a) < (fst b) &&
                                        (snd a) < (snd b) &&
                                        (fst b) - (fst a) == (snd b) - (snd a)
                                        ]

    --part 2
    putStrLn $ ("total rot squares:" ++) $ show $ sum [1|
                                        (ax,ay)<-tree_positions,
                                        (bx,by)<-tree_positions,
                                        ax<bx,
                                        ay<=by,
                                        let dx=bx-ax,let dy=by-ay,
                                        HashSet.member (bx-dy, by+dx) tree_set,
                                        HashSet.member (ax-dy, ay+dx) tree_set
                                        ]



main :: IO ()
main = do
    solve "input.ex1"
    solve "input.ex2"
    solve "input.ex30"
    solve "input"
