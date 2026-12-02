{-# LANGUAGE PostfixOperators #-}
module AoC.DayTwo.PartTwo where

import Data.Tuple (snd)
import Data.List
  ( sort
  , sortBy
  , sortOn
  )

run :: IO ()
run = do
  robotProgram <- readFile "inputs/DayTwo"

  let optimizedProgram = optimizeRobotProgram $ filter (/= '\n') robotProgram

  let totalDistance = travel optimizedProgram 0 road

  putStrLn $ show totalDistance

optimizeRobotProgram :: String -> String
optimizeRobotProgram program =
  let order = defineOrder 'r'
  in  sortBy
      (\ char char' ->
         let index = lookup char order
             index' = lookup char' order
         in  compare index' index
      )
      program

defineOrder :: Char -> [(Char, Int)]
defineOrder c =
  let startingRoad = tail $ dropWhile (/= c) road
      furthest = getDistance c startingRoad
      charInBetween = take furthest startingRoad
      indexedChar = zip charInBetween [0..]
  in  sortOn snd $ (c, furthest + 1) : indexedChar

getDistance :: Char -> String -> Int
getDistance goal = length . takeWhile (/= goal)  

travel :: String -> Int -> String -> Int
travel [] acc _ = acc
travel (instruction:instructions) acc currentRoad =
  let (distance, remainingRoad) = move instruction currentRoad
  in  travel instructions (acc + distance) remainingRoad

type Distance = Int
type RemainingRoad = String
move :: Char -> String -> (Distance, RemainingRoad)
move instruction road' =
  let distance =
        let base = head road'
        in
          if base == instruction
          then (length $ takeWhile (/= instruction) $ tail road') + 1
          else length $ takeWhile (/= instruction) road'
          
      remainingRoad = drop distance road'
  in  (distance, remainingRoad)
    
road :: String
road = cycle "roygbv"

