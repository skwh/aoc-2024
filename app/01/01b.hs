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

countOccurances :: Int -> [Int] -> Int
countOccurances _ [] = 0
countOccurances x (y:ys) = if x == y
                           then (countOccurances x ys) + 1
                           else countOccurances x ys

makeSimilarityScores :: ([Int], [Int]) -> [Int]
makeSimilarityScores ([], ys) = []
makeSimilarityScores (x:xs, ys) = (x * countOccurances x ys) : (makeSimilarityScores (xs, ys))

main = do
  file <- readFile "input/01/01.txt"
  let pairs = fromRight [] $ parseInputFile file
      sepLists = unzip pairs
      scores = makeSimilarityScores sepLists
      answer = sum scores
  print answer