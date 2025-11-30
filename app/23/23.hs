module TwentyThree (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import qualified Data.Map.Strict as MS
import qualified Data.Set as S
import Data.Either (fromRight)
import Data.Maybe
import Data.List (subsequences)
import Debug.Trace (trace)

subsequencesOfLength :: Int -> [a] -> [[a]]
subsequencesOfLength n as = [ p | p <- subsequences as
                                , length p == n ]

type Computer = String
type NetworkMap = MS.Map String [Computer]
type MapEntry = (String, [Computer])
type Connection = (Computer, Computer)

lineP :: Parser Connection
lineP = do
  a <- Parsec.many1 Parsec.letter
  Parsec.char '-'
  b <- Parsec.many1 Parsec.letter
  return (a, b)

inputP :: Parser [Connection]
inputP = do
  connections <- Parsec.sepBy1 lineP Parsec.endOfLine
  Parsec.eof
  return connections

readInputFile = Parsec.parse inputP "(source)"

insertConnection :: Connection -> NetworkMap -> NetworkMap
insertConnection (a,b) mp = MS.insertWith (++) a [b] mp

makeNetworkMap :: [Connection] -> NetworkMap -> NetworkMap
makeNetworkMap [] mp = mp
makeNetworkMap ((a,b):cs) mp = 
  let insertA = insertConnection (a,b) mp
      insertB = insertConnection (b,a) insertA
  in makeNetworkMap cs insertB

checkGrouping :: Computer -> [Computer] -> NetworkMap -> Bool
checkGrouping t [] mp = True
checkGrouping t (c:cs) mp = (tMatches && tRestMatches) && (checkGrouping c cs mp)
  where tMatches = t `elem` (fromMaybe [] $ MS.lookup c mp)
        tRestMatches = checkGrouping t cs mp
  
findGroupsOfN :: Int -> NetworkMap -> [[Computer]]
findGroupsOfN n mp = find' n (MS.toList mp) mp S.empty
  where find' :: Int -> [MapEntry] -> NetworkMap -> S.Set [Computer] -> [[Computer]]
        find' n [] mp s = S.toList s
        find' n ((c, cns):es) mp s = find' n es mp updatedS
          where updatedS = S.union s intermediateSet
                intermediateSet = S.map (S.toAscList) $ S.fromList validGroupings
                validGroupings = [ (S.fromList gr) | gr@(g:gs) <- (subsequencesOfLength n (c:cns)) 
                                                                   , checkGrouping g gs mp ]

startsWith :: Char -> String -> Bool
startsWith c (l:ls) = c == l

countMatchingConnections :: Char -> [[Computer]] -> [[Computer]]
countMatchingConnections _ [] = []
countMatchingConnections l ccs = filter (any (startsWith l)) ccs

main = do
  file <- readFile "input/23/23.txt" 
  let connections = fromRight [] $ readInputFile file
      networkmap = makeNetworkMap connections MS.empty
      groupsOfThree = findGroupsOfN 3 networkmap
      matches = countMatchingConnections 't' groupsOfThree
  print matches
  print $ length matches

