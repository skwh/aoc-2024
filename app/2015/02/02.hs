module TwentyFifteenTwo (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import Data.Either (fromRight)
import Debug.Trace (trace)

type Dimensions = (Int, Int, Int)

numberP :: Parser Int
numberP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

dimensionP :: Parser Dimensions
dimensionP = do
  l <- numberP
  Parsec.char 'x'
  w <- numberP
  Parsec.char 'x'
  h <- numberP
  return (l, w, h)

inputP :: Parser [Dimensions]
inputP = do
  ds <- Parsec.sepBy1 dimensionP Parsec.newline
  Parsec.eof
  return ds

readInputFile = Parsec.parse inputP "(source)"

paperNeeded :: Dimensions -> Int
paperNeeded (l,w,h) =
  let a = l*w
      b = w*h
      c = h*l
      sm = minimum [a,b,c]
      aa = l * 2
      bb = w * 2
      cc = h * 2
      pma = aa + bb
      pmb = bb + cc
      pmc = cc + aa
      smp = minimum [pma, pmb, pmc]
      v = l * w * h
  in smp + v

main = do
  file <- readFile "input/2015/02/02.txt"
  let result = fromRight [] $ readInputFile file
      answer = sum $ map paperNeeded result
  print answer