module OneA (main) where

import Data.Either (fromRight)
import qualified Text.Parsec as Parsec
import Data.List (sort)

lineP :: Parsec.Parsec String () (Int, Int)
lineP = do
  num1 <- Parsec.many1 Parsec.digit
  Parsec.many1 Parsec.space
  num2 <- Parsec.many1 Parsec.digit
  return (read num1, read num2)

inputP = do
  lines <- Parsec.sepBy1 lineP Parsec.newline
  Parsec.eof
  return lines

parseInputFile = Parsec.parse inputP "(source)"

both :: (a, a) -> (a -> b) -> (b, b)
both (x, y) f = (f x, f y)

zipPairs :: ([Int], [Int]) -> [(Int, Int)]
zipPairs (x:[], y:[]) = (x,y) : []
zipPairs (x:xs, y:ys) = (x,y) : zipPairs(xs, ys)

distance :: Int -> Int -> Int
distance a b = abs (a - b)

main = do
  file <- readFile "input/01/01.txt"
  let pairs = fromRight [] $ parseInputFile file
      sepLists = unzip pairs
      sortLists = both sepLists sort
      pairLists = uncurry zip sortLists
      diffs = map (uncurry distance) pairLists
      answer = sum diffs
  print answer