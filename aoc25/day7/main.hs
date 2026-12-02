import System.IO (readFile)
import Data.List
import Data.List.Split
import Data.Maybe
import Debug.Trace


get_cache:: [[Int]] -> (Int,Int)-> Int
get_cache g (x,y)= if ((x>=0) && (y>=0) && (y<((length g))) && (x<((length (g!!0))))) 
                    then (g!!y)!!x
                    else 0


get_index:: [[Char]] -> (Int,Int)-> Char
get_index g (x,y)= if ((x>=0) && (y>=0) && (y<((length g))) && (x<((length (g!!0))))) 
                    then (g!!y)!!x
                    else '\0'

set_index::[[a]] -> (Int,Int)-> a ->[[a]]
set_index b (x,y) c = (take y b) ++ [(take x (b!!y))++ [c] ++(drop (x+1) (b!!y))]++ (drop (y+1) b)


-- dfs, look at one node of the tree and update the tree and return it
lazercycle :: [[Char]] -> (Int,Int)-> ([[Char]],Int)
lazercycle b (x,y)
        -- | trace ("b = \n" ++ unlines b) False = undefined -- This line is for tracing
        | (get_index b (x,y))=='\0' = (b,0)
        | (get_index b (x,y))=='|' = (b,0)
        | (get_index b (x,y))=='.' = lazercycle (set_index b (x,y) '|') (x,y+1)
        | (get_index b (x,y))=='S' = lazercycle b (x,y+1)
        | (get_index b (x,y))=='^' =  (bpp,s1+s2 + 1)
                                            where 
                                                (bp,s1) = lazercycle b (x-1,y)
                                                (bpp,s2) = lazercycle bp (x+1,y)


timelines :: [[Char]] -> [[Int]] -> (Int,Int)-> ([[Char]],[[Int]],Int)
timelines b c (x,y)
        -- | trace ("b = \n" ++ unlines b) False = undefined -- This line is for tracing
        | (get_index b (x,y))=='\0' = (b,c,1)
        | (get_index b (x,y))=='|' = (b,c,0)
        | (get_index b (x,y))=='.' = timelines b c (x,y+1)
        | (get_index b (x,y))=='S' = timelines b c (x,y+1)
        | (get_index b (x,y))=='^' = if (get_cache c (x,y)) > 0 then (b,c,get_cache c (x,y)) else (bpp,(set_index c2 (x,y) (s1+s2)),s1+s2)
                                            where 
                                                (bp,c1,s1) = timelines b c (x-1,y)
                                                (bpp,c2,s2) = timelines bp c1 (x+1,y)

main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"


    let example_lines = lines example_file
    let listOfLines = lines fileContent

    let (board_ex,score_ex)= lazercycle example_lines (fromJust (elemIndex 'S' (head example_lines)),0)
    let (board,score)= lazercycle listOfLines (fromJust (elemIndex 'S' (head listOfLines)),0)

    mapM_ print $ board_ex
    print $ score_ex

    -- mapM_ print $ board
    print $ score


    let c1 = replicate (length example_lines) (replicate (length (head example_lines)) 0)
    let c2 = replicate (length listOfLines) (replicate (length (head listOfLines)) 0)

    let (board_ex2,cache1,score_ex2)= timelines example_lines c1 (fromJust (elemIndex 'S' (head example_lines)),0)
    let (board2,cache2,score2)= timelines listOfLines c2 (fromJust (elemIndex 'S' (head listOfLines)),0)



    print $ score_ex2

    print $ score2
