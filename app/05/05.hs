module Five (main) where

import qualified Text.Parsec as Parsec
import Data.Either (fromRight)
import Text.Parsec.String (Parser)
import Data.List (find)
import Data.Maybe (mapMaybe)

numberP :: Parser Int
numberP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

type Rule = (Int, Int)
type Update = [Int]

ruleP :: Parser Rule
ruleP = do
  num1 <- numberP
  Parsec.char '|'
  num2 <- numberP
  return (num1, num2)

rulesP :: Parser [Rule]
rulesP = Parsec.sepEndBy1 ruleP Parsec.newline 

updateP :: Parser Update
updateP = Parsec.sepBy1 numberP $ Parsec.char ','

updatesP :: Parser [Update]
updatesP = Parsec.sepBy1 updateP Parsec.newline 

inputP = do
  rules <- rulesP
  Parsec.newline
  updates <- updatesP
  Parsec.eof
  return (rules, updates)

readInputFile = Parsec.parse inputP "(source)" 

getMiddle :: [Int] -> Maybe Int
getMiddle xs =
  if (length xs) `mod` 2 == 0
  then Nothing
  else m' [] xs
  where 
    m' as [] = Nothing
    m' as (b:bs) =
      if length as == length bs
      then Just b
      else m' (as ++ [b]) bs

testPageOrder :: Int -> [Rule] -> Update -> Bool
testPageOrder p rs ns =
  let matchingRules = fst <$> filter ((==p) . snd) rs
  in foldr (||) False $ map (\n -> n `elem` ns) matchingRules

checkUpdate :: [Rule] -> Update -> Bool
checkUpdate rs [] = True
checkUpdate rs (n:ns) = (not $ testPageOrder n rs ns) && checkUpdate rs ns

main = do
  file <- readFile "input/05/05.txt"
  let (rules, updates) = fromRight ([], []) $ readInputFile file
      correctUpdates = filter (checkUpdate rules) updates
      middles = mapMaybe getMiddle correctUpdates
      result = sum middles
  print result