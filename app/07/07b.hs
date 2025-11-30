module SevenTwo (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import Data.Either (fromRight)
import Data.List (permutations, nub)

type Equation = (Int, [Int])
data Operation = Add | Multiply | Concatenate deriving (Eq, Show)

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
operate a b Concatenate = read (show a ++ show b)

solve :: Int -> [Int] -> Bool
solve a [b] = a == b
solve a (x:y:zs) = foldl (||) False [ solve a (r:zs) | op <- [Add, Multiply, Concatenate]
                                                     , let r = operate x y op
                                                     ,     r <= a ]

main = do
  file <- readFile "input/07/07.txt"
  let eqs = fromRight [] $ parseInputFile file
      results = (map fst) . filter ((==True) . (uncurry solve)) $ eqs
      answer = sum results
  print answer