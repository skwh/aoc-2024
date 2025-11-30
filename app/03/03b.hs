module ThreeB (main) where

import Data.Either (fromRight)
import Text.Parsec (try, (<|>))
import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)

data Contents = Do | Dont | Multiply (Int, Int) | Noise deriving (Eq, Show)

isNotNoise :: Contents -> Bool
isNotNoise Noise = False
isNotNoise _ = True

followCommands :: [Contents] -> Int
followCommands cs = f' cs True
  where f' :: [Contents] -> Bool -> Int
        f' [] _ = 0
        f' (Do:cs) _ = f' cs True
        f' (Dont:cs) _ = f' cs False
        f' ((Multiply _):cs) False = f' cs False
        f' ((Multiply (a,b)):cs) True = (a*b) + f' cs True

numberP :: Parser Int
numberP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

multiplyP :: Parser Contents
multiplyP = do
  Parsec.string "mul("
  num1 <- numberP
  Parsec.char ','
  num2 <- numberP
  Parsec.char ')'
  return $ Multiply (num1, num2)

doP :: Parser Contents
doP = do
  Parsec.string "do()"
  return Do

dontP = do
  Parsec.string "don't()"
  return Dont

noiseP :: Parser Contents
noiseP = do
  Parsec.anyChar
  return Noise

contentsP =
  try multiplyP
    <|> try dontP
    <|> try doP
    <|> noiseP

inputP = do
  result <- Parsec.many1 contentsP
  Parsec.eof
  return result

parseInputFile = Parsec.parse inputP "(source)"

main = do
  file <- readFile "input/03/03.txt"
  let content = fromRight [] $ parseInputFile file
      commands = filter isNotNoise content
      result = followCommands commands
  print result