module Two (main) where

import qualified Text.Parsec as Parsec
import Data.Either (fromRight)

data ChangeType = Increasing | Decreasing deriving (Eq, Show)
data Change = ChangeItem ChangeType Int deriving (Eq, Show)

numberP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

reportP :: Parsec.Parsec String () [Int]
reportP = Parsec.sepBy1 numberP (Parsec.char ' ')

inputP = do
  reports <- Parsec.sepBy1 reportP Parsec.newline
  Parsec.eof
  return reports

parseInputFile = Parsec.parse inputP "(source)"

count :: [a] -> (a -> Bool) -> Int
count [] _ = 0
count (a:as) f = if f a
               then 1 + (count as f)
               else 0 + (count as f)

findChanges :: [Int] -> [Change]
findChanges [] = []
findChanges [a] = []
findChanges (a:b:xs) = 
  let result = if a > b
               then (ChangeItem Decreasing (a-b))
               else (ChangeItem Increasing (b-a))
  in result : (findChanges (b:xs))

testSafeUnsafe :: [Change] -> Bool
testSafeUnsafe cs = 
  let uniform = (all (\(ChangeItem t _) -> t == Increasing) cs) || (all (\(ChangeItem t _) -> t == Decreasing) cs)
      noZeros = not $ any (\(ChangeItem _ n) -> n == 0) cs
      inBounds = all (\(ChangeItem _ n) -> n < 4 && n > 0) cs
  in uniform && noZeros && inBounds

main = do
  file <- readFile "input/02/02.txt"
  let reportLines = fromRight [] $ parseInputFile file
      changes = map findChanges reportLines
      tests = map testSafeUnsafe changes
      result = count tests (== True)
  print result