module TwentyFifteenOne (main) where

parseFile :: String -> Int -> Int
parseFile [] f = f
parseFile ('(':cs) f = parseFile cs (f+1)
parseFile (')':cs) f = parseFile cs (f-1)
parseFile _ _ = undefined

main = do
  file <- readFile "input/2015/01/01.txt"
  let result = parseFile file 0
  print result