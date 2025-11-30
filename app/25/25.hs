module TwentyFive (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec ((<|>))
import Text.Parsec.String (Parser)
import Data.Either (fromRight)
import Data.List (transpose, partition)

data EntryType = Key | Lock deriving (Eq, Show)
data Entry = Entry EntryType [String] deriving (Eq, Show)
data EntryHeight = EntryHeight EntryType [Int] deriving (Eq, Show)

bodyP :: Parser [String]
bodyP = Parsec.sepEndBy1 (Parsec.many1 $ Parsec.oneOf ".#") Parsec.newline

keyP :: Parser Entry
keyP = do
  Parsec.many1 (Parsec.char '.')
  Parsec.newline
  body <- bodyP
  return $ Entry Key body

lockP = do
  Parsec.many1 (Parsec.char '#')
  Parsec.newline
  body <- bodyP
  return $ Entry Lock body

entryP :: Parser Entry
entryP = keyP <|> lockP

inputP :: Parser [Entry]
inputP = do
  entries <- Parsec.sepBy1 entryP Parsec.newline
  Parsec.eof
  return entries

readInputFile = Parsec.parse inputP "(source)"

mapWithIndex :: (Int -> a -> b) -> [a] -> [b]
mapWithIndex f as = mi 0 f as
  where mi _ _ [] = []
        mi i f (a:as) = (f i a) : (mi (i+1) f as)

countBy :: (a -> Bool) -> [a] -> Int
countBy f as = length $ filter f as

count :: Eq a => a -> [a] -> Int
count a as = countBy (==a) as

entryToEntryHeight :: Entry -> EntryHeight
entryToEntryHeight (Entry t ls) =
  case t of
    Lock -> EntryHeight Lock $ map (count '#') (transpose ls)
    Key -> EntryHeight Key $ map ((subtract 1) . count '#') (transpose ls)

doesMatch :: EntryHeight -> EntryHeight -> Bool
doesMatch (EntryHeight Key as) (EntryHeight Lock bs) =
  all (<=5) $ map (uncurry (+)) $ zip as bs

main = do
  file <- readFile "input/25/25.txt"
  let result = fromRight [] $ readInputFile file
      entryHeights = map entryToEntryHeight result
      (keys, locks) = partition (\(EntryHeight t _) -> t == Key) entryHeights
      testHeights = [(k,l) | k <- keys
                           , l <- locks
                           , doesMatch k l]
  print $ length testHeights