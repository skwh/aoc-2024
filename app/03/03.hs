module Three (main) where

import Data.Either (fromRight)
import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import Text.Parsec ((<|>), try)

data Contents = Multiply (Int, Int) | Noise deriving (Eq, Show)

isMultiply :: Contents -> Bool
isMultiply (Multiply _) = True
isMultiply _ = False

doMultiplyAndSum :: [Contents] -> Int
doMultiplyAndSum [] = 0
doMultiplyAndSum ((Multiply (a,b)):cs) = (a*b) + doMultiplyAndSum cs
doMultiplyAndSum ((_):cs) = doMultiplyAndSum cs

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

noiseP :: Parser Contents
noiseP = do
  Parsec.anyChar
  return Noise

contentsP = try multiplyP <|> noiseP

inputP = do
 result <- Parsec.many1 contentsP
 Parsec.eof
 return result

parseInputFile = Parsec.parse inputP "(source)"

main = do
  file <- readFile "input/03/03.txt"
  let content = fromRight [] $ parseInputFile file
      commands = filter isMultiply content
      result = doMultiplyAndSum commands
  print result