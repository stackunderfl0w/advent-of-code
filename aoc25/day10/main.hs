{-# LANGUAGE OverloadedStrings #-}

import Prelude hiding (Num(..))

import Algebra.Classes
import Control.Monad.LPMonad
import Data.LinearProgram.Common
import Data.LinearProgram
import Data.LinearProgram.GLPK
import qualified Data.Map as M
import Data.LinearProgram.LinExpr


import System.IO (readFile)
import Data.List
import Data.List.Split

import Data.Ord (comparing)

import Debug.Trace

import qualified Data.Set as S
import qualified Data.Sequence as Q

bfsSteps :: Ord a => (a -> [a]) -> (a -> Bool) -> a -> Maybe Int
bfsSteps next goal start = go (Q.singleton (start, 0)) S.empty
  where
    go Q.Empty _ = Nothing
    go ((cur, d) Q.:<| rest) visited
      | goal cur               = Just d
      | cur `S.member` visited = go rest visited
      | otherwise =
          let newStates = next cur
              newPairs  = [ (s, d + 1) | s <- newStates, s `S.notMember` visited ]
          in go (rest Q.>< Q.fromList newPairs) (S.insert cur visited)

press_button:: [Bool] -> [Int] -> [Bool]
press_button lights idxs = [ if i `elem` idxs then not b else b | (i, b) <- zip [0..] lights]

press_all:: [[Int]] -> [Bool]  -> [[Bool]]
press_all idxs lights = map (press_button lights) idxs





bfs_presses :: [Bool] ->[[Int]] -> Int
bfs_presses b ps = (\(Just(x))-> x) $ bfsSteps (press_all ps) (==b) (replicate (length b) False)


parseButton :: String -> [Int]
parseButton s =
    map read (splitOn "," (init (tail s)))


n_presses:: String -> Int
n_presses s = let lights_str = head (words s)
                  buttons_str = (init . tail) (words s)
                  lights = map (\x-> if x=='#' then True else False)  ((init . tail) lights_str)
                  buttons = map parseButton buttons_str
                        in bfs_presses lights buttons



bfs_joltage::[Int] -> [[Int]] -> Int
bfs_joltage js bs = (\(Just(x))-> x) $ bfsSteps (press_all_joltage bs) (==js) (replicate (length js) 0)


n_joltage:: String -> Int
n_joltage s = let joltage_str = last (words s)
                  buttons_str = (init . tail) (words s)
                  joltage = parseButton joltage_str
                  buttons = map parseButton buttons_str
                        in bfs_joltage joltage buttons


solveJoltageILP :: [Int] -> [[Int]] -> IO (Maybe Int)
solveJoltageILP target buttons = do
    let nButtons = length buttons
        vars     = ["x" ++ show j | j <- [0..nButtons-1]]

        -- Build A matrix: A[i][j] = 1 if button j affects index i
        aMatrix = 
            [ [ if i `elem` b then 1 else 0 | b <- buttons ]
            | i <- [0 .. length target - 1]
            ]

        lp :: LP String Int
        lp = execLPM $ do
            setDirection Min

            -- Objective: minimize sum of presses
            setObjective $ Data.LinearProgram.sum (map (1 *&) vars)

            -- Constraints: A x == target
            sequence_
              [ equalTo
                   (linCombination [(aMatrix !! i !! j, vars !! j)
                                   | j <- [0..nButtons-1]])
                   (target !! i)
              | i <- [0 .. length target - 1]
              ]

            -- Each variable must be non-negative integer
            sequence_
              [ do varGeq v 0
                   setVarKind v IntVar
              | v <- vars
              ]

    -- Solve with GLPK
    (status, sol) <- glpSolveVars mipDefaults lp

    -- Extract minimal number of presses
    case sol of
      Nothing -> return Nothing
      Just m  -> 
          let presses = sum (map round (M.elems m))
          in return (Just presses)





main :: IO ()
main = do
    example_file <- readFile "input_example"
    fileContent <- readFile "input"

    -- Split the String into a list of lines
    let example_lines = lines example_file
    let listOfLines = lines fileContent

    print example_lines

    print $ map parseButton (((init . tail) (words (head example_lines))))
    print $ map parseButton (((init . tail) (words (example_lines!!1))))

    print $ map n_presses example_lines
    print $ sum (map n_presses example_lines)

    print $ map n_presses listOfLines

    print $ sum (map n_presses listOfLines)


    print ""

    print $ map n_joltage example_lines
    print $ sum (map n_joltage example_lines)

    print $ map n_joltage listOfLines

    print $ sum (map n_joltage listOfLines)

