module Nine (main) where

import Data.Map.Strict (toAscList, fromList, adjust, Map, (!))
import Data.List (replicate, elemIndex, findIndex)
import Data.Either
import Debug.Trace (trace)

data Entry = File Char | Empty deriving (Eq, Show)

isFile :: Entry -> Bool
isFile (File _) = True
isFile _ = False

indexed :: [a] -> [(Int, a)]
indexed as = i' 0 as
  where i' _ [] = []
        i' i (a:as) = (i, a) : i' (i+1) as

swap :: Int -> Int -> [a] -> [a]
swap ai bi xs = 
  let mp = fromList $ indexed xs
      a = mp ! ai
      b = mp ! bi
      ua = adjust (\_ -> b) ai mp
      ub = adjust (\_ -> a) bi ua
  in map snd $ toAscList ub
      
makeEntryMap :: String -> [Entry]
makeEntryMap s = m' 0 s
  where m' :: Int -> String -> [Entry]
        m' _ [] = []
        m' i [a] = replicate (read [a]) (File (ci i))
        m' i (a:b:cs) = replicate (read [a]) (File (ci i)) ++ (replicate (read [b]) (Empty)) ++ m' (i+1) cs
        ci i = head $ show i

showEntryMap :: [Entry] -> String
showEntryMap [] = []
showEntryMap ((File c):cs) = c : showEntryMap cs
showEntryMap (Empty:cs) = '.' : showEntryMap cs

swapElements :: [Entry] -> Either [Entry] [Entry]
swapElements es
  | allSorted = Left es
  | otherwise = Right $ swapped
  where (file, rest) = break (==Empty) es
        allSorted = all (==Empty) rest -- the list is sorted if the entire rest are empties
        (Just fei) = elemIndex Empty es
        (Just rlfi) = findIndex (isFile) (reverse es)
        lfi = (length es - 1) - rlfi
        swapped = swap fei lfi es

swapComplete :: [Entry] -> [Entry]
swapComplete es =
  let intermediate = swapElements es
  in if isLeft intermediate
     then es
     else swapComplete (fromRight [] intermediate)

computeChecksum :: [Entry] -> Int
computeChecksum es = c' 0 es
  where c' _ [] = 0
        c' i (Empty:es) = c' (i+1) es
        c' i ((File e):es) = i * (read [e]) + c' (i+1) es

main = do
  file <- readFile "input/09/09.txt"
  let result = makeEntryMap file
      final = swapComplete result
      value = computeChecksum final
  print value