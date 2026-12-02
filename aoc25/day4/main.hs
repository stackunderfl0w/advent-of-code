import System.IO (readFile)
import Data.List (lines)


xor :: Bool -> Bool -> Bool
xor a b = a /= b

get_square:: [[Bool]] -> (Int,Int) -> Bool
get_square b (x,y)  | x<0 || y<0 || x>=length b || y>=length (b!!0)= False
                    | otherwise = ((b!!x)!!y)


square_removeable:: [[Bool]] -> (Int,Int) -> Bool
square_removeable b (x,y) = get_square b (x,y) && ((sum (map (fromEnum . get_square b) squares))<5)
                            where squares = [(xx,yy)| xx <- [x-1..x+1], yy <-[y-1..y+1]]

square_remove_Row:: [[Bool]] -> (Int,Int) -> [Bool]
square_remove_Row b (x,y) = if y>=(length (b!!0)) then [] else ( get_square b (x,y)) `xor` (( square_removeable b (x,y))) : (square_remove_Row b (x,y+1))



square_remove:: [[Bool]] -> Int -> [[Bool]]
square_remove bs i = if i>=(length bs) then [] else square_remove_Row bs (i,0):square_remove bs (i+1)

remove_while:: [[Bool]] -> [[Bool]]
remove_while b = if b == bs then b else remove_while bs
                    where bs = square_remove b 0

main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent


    let decoded_grid_ex = map (\x-> map (\y-> if y=='@' then True else False) x) example_lines
    let decoded_grid = map (\x-> map (\y-> if y=='@' then True else False) x) listOfLines

    mapM_ print decoded_grid_ex


    let squares_ex= [(x,y)| x <- [0..((length decoded_grid_ex)-1)], y <-[0..((length (decoded_grid_ex!!0))-1)]]
    let squares= [(x,y)| x <- [0..((length decoded_grid)-1)], y <-[0..((length (decoded_grid!!0))-1)]]

    print (sum (map (fromEnum . square_removeable decoded_grid_ex) squares_ex))  
    print (sum (map (fromEnum . square_removeable decoded_grid) squares))  

    mapM_ print (square_remove decoded_grid_ex  0)
    print ""
    mapM_ print (remove_while decoded_grid_ex)

    print $ (sum (map fromEnum ((concat) (decoded_grid_ex)))) -(sum (map fromEnum ((concat) (remove_while decoded_grid_ex))))
    print $ (sum (map fromEnum ((concat) (decoded_grid)))) -(sum (map fromEnum ((concat) (remove_while decoded_grid))))

