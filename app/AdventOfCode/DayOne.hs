module AdventOfCode.DayOne where

import qualified Data.Set as Set
import Data.List (sort)

main :: IO ()
main = do
  fileInput <- readFile "inputs/DayOne"
  
  let numbers = map read (lines fileInput) :: [Int]

  let uniqueNumbers = removeDuplicates numbers

  let numberCounts = countOccurences uniqueNumbers numbers

  -- Part 1 (reverse $ sort numberCounts)
  -- Part 2 take 3 $ sort numberCounts
  let topNumberCounts = take 3 $ sort numberCounts

  -- Extract number from NumCount type
  let topNumbers =
        fmap
        (\ (NumCount (num, _)) -> num)
        topNumberCounts

  putStrLn $ show $ foldr (*) 1 topNumbers

removeDuplicates :: [Int] -> [Int]
removeDuplicates = Set.toList . Set.fromList

countOccurences :: [Int] -> [Int] -> [NumCount]
countOccurences uniqueNumbers numbers =
  map
  (\ uniqueNum ->
     NumCount $           
     ( uniqueNum
     , length $ keepNumber uniqueNum numbers
     )
  )
  uniqueNumbers

keepNumber :: Int -> [Int] -> [Int]
keepNumber number numbers = filter (== number) numbers

-- Typeclass instances

newtype NumCount = NumCount (Int, Int)

instance Eq NumCount where
  NumCount (_, b) == NumCount (_, b') = b == b'

instance Ord NumCount where
  NumCount (_, b) <= NumCount (_, b') = b <= b'

instance Show NumCount where
  show (NumCount a) = show a
  
