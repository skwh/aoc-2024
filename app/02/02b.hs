module TwoB (main) where

import qualified Text.Parsec as Parsec
import Data.Either (fromRight)

data ChangeType = Inc | Dec | None deriving (Eq, Show)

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

count :: (a -> Bool) -> [a] -> Int
count f as = length $ filter f as

-- Drops the first item which matches the predicate and returns the rest of the list
exclude :: [a] -> (a -> Bool) -> [a]
exclude xs f = e' [] xs f
  where e' rs [] f = rs
        e' rs (x:xs) f = if f x
                         then rs ++ xs
                         else e' (rs ++ [x]) xs f


isSafeBy :: ([Int] -> Bool) -> [Int] -> Bool
isSafeBy f xs = isSafe' xs None
  where isSafe' :: [Int] -> ChangeType -> Bool
        isSafe' [] _ = True
        isSafe' [a] _ = True
        isSafe' (a:b:cs) chg =
          let diff = a - b
              absDiff = abs diff
              currentChg = if diff > 0
                           then Inc
                           else Dec
              outOfBounds = absDiff > 3 || absDiff < 1
              seqBreak = chg /= currentChg && chg /= None
          in if outOfBounds || seqBreak
             then f (exclude xs (==b))
             else isSafe' (b:cs) currentChg  

isSafe :: [Int] -> Bool
isSafe = isSafeBy (isSafeBy (\_ -> False))

main = do
  file <- readFile "input/02/02.txt"
  let reportLines = fromRight [] $ parseInputFile file
      safeLines = map (\l -> (l, isSafe l)) reportLines
  print safeLines