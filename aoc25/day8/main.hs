import System.IO (readFile)
import Data.List
import Data.List.Split

import Data.Ord (comparing)

import Debug.Trace


distance :: [Int] -> [Int] -> Double
distance (x1:y1:z1:[]) (x2:y2:z2:[]) = (sqrt . fromIntegral) ((x1 - x2)^2 + (y1 - y2)^2 + (z1 - z2)^2)

distances:: [[Int]] -> [(Double,[Int],[Int])]
distances [p] = [] 
distances (p:ps) =  (map (\x-> (distance p x,p,x)) ps)++distances ps

join_nodes:: [[[Int]]] -> ([Int],[Int]) -> [[[Int]]]
join_nodes lists (a,b) = rest++ [concat ab]
                            where (rest,ab)= partition (\xs -> notElem a xs && notElem b xs) lists

connect_shortest::[[[Int]]] -> Int -> [[[Int]]]
connect_shortest js c= let dists= take c (sortBy (comparing (\(x,_, _)-> x)) (distances (concat js))) in
                            foldl join_nodes js (map (\(_,x,y)-> (x,y)) dists)


conect_last::[[[Int]]] -> [(Double,[Int],[Int])] -> Int
conect_last js [] = conect_last js (sortBy (comparing (\(x,_, _)-> x)) (distances (concat js)))
conect_last js ((_,n1,n2):ds) = if length (join_nodes js (n1,n2)) == 1 then (head n1) * (head n2) else conect_last (join_nodes js (n1,n2)) ds

main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    let junctions_ex=map ( map (read:: String->Int) . splitOn ",") (example_lines)
    let junctions=map ( map (read:: String->Int) . splitOn ",") ( listOfLines)

    mapM_ print junctions_ex
    mapM_ print junctions

    let circuits_ex=map (:[]) junctions_ex::[[[Int]]]
    let circuits=map (:[]) junctions::[[[Int]]]

    print circuits_ex


    let connected_ex = (connect_shortest circuits_ex 10)
    let connected = (connect_shortest circuits 1000)
    print ""
    mapM_ print $  connected_ex
    print ""
    mapM_ print $  sortOn length connected_ex


    print $ foldl (*) 1 (map length (take 3 (reverse (sortOn length connected_ex))))
    print $ foldl (*) 1 (map length (take 3 (reverse (sortOn length connected))))

    print $ conect_last circuits_ex []
    print $ conect_last circuits []
