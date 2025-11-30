module TwentyFifteenOneB (main) where

parseFile :: String -> Int -> Int -> Int
parseFile [] f idx = idx
parseFile _ (-1) idx = idx
parseFile ('(':cs) f idx = parseFile cs (f+1) (idx+1)
parseFile (')':cs) f idx = parseFile cs (f-1) (idx+1)
parseFile _ _ _ = undefined

main = do
  file <- readFile "input/2015/01/01.txt"
  let result = parseFile file 0 0
  print result