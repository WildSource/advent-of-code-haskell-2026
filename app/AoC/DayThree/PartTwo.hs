module AoC.DayThree.PartTwo where

-- UNSOLVED
import qualified Data.Set as Set

run :: IO ()
run = do
  fileContent <- readFile "inputs/test"
  let forestMap = lines fileContent
  
  let trees = findTrees forestMap 0 []
  
  let possibleDistances = removeDuplicates $ concat $ fmap (computePossibleDistances trees) trees
  
  let possibleSquares =
        [ computeSquare tree distance | tree <- trees, distance <- possibleDistances ]
        
  let width = length $ head forestMap
  let height = length forestMap
  let validPossibleSquares = filter (isPossibleSquare width height) possibleSquares
  
  putStrLn $ show $ countSquares trees validPossibleSquares

{-
A ●─────────● B 
  │         │
  │         │
  │         │
D ●─────────● C 
-}
isValidSquare :: Square -> Bool
isValidSquare square =
  let sideAB =
        distanceBetweenPoints (topLeft square) (topRight square)
      sideAD =
        distanceBetweenPoints (topLeft square) (bottomLeft square)
      sideCB =
        distanceBetweenPoints (bottomRight square) (topRight square)
      sideCD =
        distanceBetweenPoints (bottomRight square) (bottomLeft square)
      
      diagonalAC = distanceBetweenPoints (topLeft square) (bottomRight square)
      diagonalBD = distanceBetweenPoints (topRight square) (bottomLeft square)
      
      equalSides = sideAB == sideAD && sideAD == sideCB && sideCB == sideCD
      equalDiagonals = diagonalAC == diagonalBD
      
  in  equalSides && equalDiagonals 
  where
    distanceBetweenPoints :: (Int, Int) -> (Int, Int) -> Float
    distanceBetweenPoints (x, y) (x', y') =
      let xf = fromIntegral x :: Float
          xf' = fromIntegral x' :: Float
          yf = fromIntegral y :: Float
          yf' = fromIntegral y' :: Float
      in  sqrt $ (xf' - xf) ** 2 + (yf' - yf) ** 2

type X = Int
type Y = Int
type Tree = (X, Y)
findTrees :: [String] -> Int -> [(X, Y)] -> [Tree]
findTrees [] _ acc = acc
findTrees (trees:forest) y acc =
  let indexedTrees = zip trees [0..]
      computedTrees = getTreesOnRow y indexedTrees
  in  findTrees forest (y + 1) (acc ++ computedTrees)
  where
    getTreesOnRow :: Int -> [(Char,X)] -> [(X,Y)]
    getTreesOnRow rowIndex indexedTrees =
      fmap (\ (_, x) -> (x, rowIndex)) $ filter ((== treeChar) . fst) indexedTrees
    
    treeChar :: Char
    treeChar = '#'      

type Distance = Int
computePossibleDistances :: [Tree] -> Tree -> [Distance]
computePossibleDistances trees (x, _) =
  filter (> 0) $ removeDuplicates $ fmap (\ (x', _) ->  x' - x) trees

-- Doesn't compute a square backwards from origin
-- Origin being top left point
computeSquare :: Tree -> Distance -> Square
computeSquare pos@(x, y) distance =
  let computedX = x + distance
      computedY = y + distance
  in
    Square
      pos
      (computedX, y)
      (x, computedY)
      (computedX, computedY)

checkSquare :: [Tree] -> Square -> Bool
checkSquare trees square =
  let points = toList square
  in and $ fmap (`elem` trees) points

isPossibleSquare :: Int -> Int -> Square -> Bool
isPossibleSquare width height (Square { topRight, bottomLeft }) =
  and
  [ distanceXIsValid width topRight
  , distanceYIsValid height bottomLeft
  ]
  where
    distanceXIsValid :: Int -> (Int, Int) -> Bool
    distanceXIsValid maxLength (x, _) = x <= maxLength

    distanceYIsValid :: Int -> (Int, Int) -> Bool
    distanceYIsValid maxLength (_, y) = y <= maxLength

countSquares :: [Tree] -> [Square] -> Int
countSquares trees = length . filter id . fmap (checkSquare trees)

-- Types and helper functions

data Square = Square
 { topLeft :: (X, Y)
 , topRight :: (X, Y)
 , bottomLeft :: (X, Y)
 , bottomRight :: (X, Y)
 } deriving Show

toList :: Square -> [(X, Y)]
toList (Square tl tr bl br) =
  [tl, tr, bl, br]

removeDuplicates :: [Int] -> [Int]
removeDuplicates = Set.toList . Set.fromList

