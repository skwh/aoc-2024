module Seven (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import Data.Either (fromRight)
import Data.List (permutations, nub)

type Equation = (Int, [Int])
data Operation = Add | Multiply deriving (Eq, Show)

numberP :: Parser Int
numberP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

lineP = do
  result <- numberP
  Parsec.char ':'
  Parsec.space
  numbers <- Parsec.sepBy1 numberP (Parsec.char ' ')
  return (result, numbers)

inputP = do
  eqs <- Parsec.sepBy1 lineP Parsec.newline
  Parsec.eof
  return eqs

parseInputFile = Parsec.parse inputP "(source)"

operate :: Int -> Int -> Operation -> Int
operate a b Multiply = a * b
operate a b Add = a + b

doOperation :: [Int] -> [Operation] -> Int
doOperation [a] _ = a
doOperation (a:b:cs) (o:ops) = 
  let r = operate a b o 
  in doOperation (r:cs) ops

doOperationInBounds :: Int -> [Int] -> [Operation] -> Int
doOperationInBounds _ [a] _ = a
doOperationInBounds x (a:b:cs) (o:ops) = 
  let r = operate a b o 
  in if r > x
     then 0
     else doOperation (r:cs) ops

getOperationLists :: Int -> [[Operation]]
getOperationLists l = [ ms ++ as | x <- [0..l]
                                 , let ms = replicate x Multiply
                                       as = replicate (l-x) Add ]

getOperationPermutations :: Int -> [[Operation]]
getOperationPermutations = nub . (concatMap permutations) . getOperationLists

getOperationResults :: Int -> [Int] -> [[Operation]] -> [Int]
getOperationResults a xs = map (doOperationInBounds a xs)

generateResultsByEquation :: Equation -> [Int]
generateResultsByEquation (a, xs) = getOperationResults a xs (getOperationPermutations (length xs - 1))

verifyEquation :: Equation -> Bool
verifyEquation e@(r, xs) = r `elem` (generateResultsByEquation e)

main = do
  file <- readFile "input/07/07.txt"
  let eqs = fromRight [] $ parseInputFile file
      ors = map generateResultsByEquation eqs
      rs = (map fst) . filter ((==True) . verifyEquation) $ eqs
      answer = sum rs
  print answer