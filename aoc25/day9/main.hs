{-# LANGUAGE BangPatterns #-}
import System.IO (readFile)
import Data.List
import Data.List.Split

import Data.Ord (comparing)

import Debug.Trace

import qualified Data.Set      as S
import qualified Data.Sequence as Q                -- a real queue

-- | Flood-fill the exterior; turn every interior 0 into 1.
fillInterior :: [[Int]] -> [[Int]]
fillInterior g =
  let !h = length g
      !w = length (head g)

      inBounds (x,y) = x>=0 && x<w && y>=0 && y<h
      cell (x,y)     = (g !! y) !! x

      -- 1. queue of all border zeros
      border0 = [ (x,0)   | x <- [0..w-1], cell (x,0)   == 0 ] ++
                [ (x,h-1) | x <- [0..w-1], cell (x,h-1) == 0 ] ++
                [ (0,y)   | y <- [0..h-1], cell (0,y)   == 0 ] ++
                [ (w-1,y) | y <- [0..h-1], cell (w-1,y) == 0 ]

      -- 2. BFS over the zero-cells that are reachable from the border
      exterior = go (S.fromList border0) (Q.fromList border0)
        where
          go !seen Q.Empty = seen
          go !seen (p Q.:<| qs) =
            let ns = [ n | n <- neigh p, cell n == 0, S.notMember n seen ]
                neigh (x,y) = filter inBounds [(x+1,y),(x-1,y),(x,y+1),(x,y-1)]
                seen' = foldr S.insert seen ns
            in go seen' (qs Q.>< Q.fromList ns)

      -- 3. rebuild the grid
      newVal xy v
        | v == 1            = 1               -- edge stays edge
        | S.member xy exterior = 0            -- exterior 0 stays 0
        | otherwise         = 1               -- interior 0 becomes 1
  in [ [ newVal (x,y) v | (x,v) <- zip [0..] row ]
     | (y,row)        <- zip [0..] g ]



set_index::[[Int]] -> (Int,Int) ->[[Int]]
set_index b (x,y) = (take y b) ++ [(take x (b!!y))++ [1] ++(drop (x+1) (b!!y))]++ (drop (y+1) b)


get_index:: [[Int]] -> (Int,Int)-> Int
get_index g (x,y)= if ((x>=0) && (y>=0) && (y<((length g))) && (x<((length (g!!0))))) 
                    then (g!!(y))!!(x)
                    else 0


rest_of_row::[[Int]] -> (Int,Int) ->[Int]
rest_of_row b (x,y) = drop x (b!!y)

mark_squares:: [[Int]] -> [[Int]] -> [[Int]]
mark_squares bs ((x1:y1:[]):p@(x2:y2:[]):ps) = mark_squares applied (p:ps)
                                            where applied=(foldl set_index bs [(x,y)| x<-[(min x1 x2)..(max x1 x2)],y<-[(min y1 y2)..(max y1 y2)]])
mark_squares bs _ =  bs

    -- foldl set_index bs shaded
    --             where area = [(x,y)| x<-[0..((length bs)-1)],y<-[0..((length bs)-1)]]
    --                   shaded = filter (\loc-> ((get_index bs loc) ==1) || (odd (sum (rest_of_row bs loc)))) area


floodfill::[[Int]] -> (Int,Int) ->[[Int]]
floodfill bs (x,y) = if get_index bs (x,y) == 0 then foldl floodfill (set_index bs (x,y)) [(x+1,y),(x-1,y),(x,y+1),(x,y-1)] else bs

dist:: ([Int],[Int]) -> Int
dist ((x1:y1:[]), (x2:y2:[])) = (abs (x2-x1)+1) *(abs(y2-y1)+1)

tile_count:: [[Int]] ->([Int],[Int]) -> Int
tile_count bs ((x1:y1:[]), (x2:y2:[])) = sum (map (\loc-> if ((get_index bs loc) ==1) then 1 else (if odd (sum (rest_of_row bs loc)) then 1 else 0)) area)
                                where area = [(x,y)| x<-[(min x1 x2)..(max x1 x2)],y<-[(min y1 y2)..(max y1 y2)]]


main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    let squares_ex=map ( map (read:: String->Int) . splitOn ",") (example_lines)
    let squares=map ( map (read:: String->Int) . splitOn ",") ( listOfLines)

    mapM_ print squares_ex

    let rects_ex = map dist [(l,r)|l<- squares_ex,r<- squares_ex]
    let rects = map dist [(l,r)|l<- squares,r<- squares]

    -- mapM_ print rects_ex


    print $ maximum rects_ex
    print $ maximum rects

    -- print (concat squares_ex)
    let rects_size_ex=maximum (concat squares_ex)+1
    let rects_size=maximum (concat squares)+1

    let c1 = replicate (rects_size_ex) (replicate (rects_size_ex) 0)
    let c2 = replicate (rects_size) (replicate (rects_size) 0)

    -- let marked_ex = mark_squares c1 (last squares_ex: squares_ex)
    -- let marked = mark_squares c2 (last squares: squares)

    -- -- let marked_ex = mark_squares c1 [[1,1],[1,5]]

    -- mapM_ print marked_ex
    -- let marked_filled_ex = floodfill marked_ex (8,2)
    -- mapM_ print marked_filled_ex

    let marked_ex      = mark_squares c1 (last squares_ex : squares_ex)
    let filledGrid_ex  = fillInterior marked_ex

    mapM_ print filledGrid_ex

    let marked      = mark_squares c2 (last squares : squares)
    let filledGrid  = fillInterior marked


    print $ filledGrid!!0




    -- mapM_ print marked
    print $ maximum (map (tile_count marked_ex) [(l,r)|l<- squares_ex,r<- squares_ex])

