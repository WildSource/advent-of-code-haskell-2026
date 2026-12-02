{-# LANGUAGE PostfixOperators #-}
module AdventOfCode.DayTwo where

main :: IO ()
main = do
  robotProgram <- readFile "inputs/DayTwo"

  -- So that travel can actually terminate
  let robotProgram' = filter (/= '\n') robotProgram

  let totalDistance = travel robotProgram' 0 road

  putStrLn $ show totalDistance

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

finiteRoad :: String
finiteRoad = "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv"
