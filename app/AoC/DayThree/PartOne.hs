module AoC.DayThree.PartOne where

run :: IO ()
run = do
  fileContent <- readFile "inputs/DayThree"
  putStrLn fileContent

