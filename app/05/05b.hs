module Five (main) where

import qualified Data.Map.Strict as MS
import Data.Map.Strict ((!))
import qualified Text.Parsec as Parsec
import Data.Either (fromRight)
import Text.Parsec.String (Parser)
import Data.List (find, sortOn)
import Data.Maybe (mapMaybe)
import Data.Tuple (swap)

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

getBadPage :: Int -> [Rule] -> Update -> Maybe Int
getBadPage p rs ns =
  let matchingRules = fst <$> filter ((==p) . snd) rs
  in snd <$> (find fst $ map (\n -> (n `elem` ns, n)) matchingRules)

getFirstBadPage :: [Rule] -> Update -> Maybe (Int, Int)
getFirstBadPage rs [] = Nothing
getFirstBadPage rs (n:ns) =
  let test = getBadPage n rs ns
  in case test of
      Nothing -> getFirstBadPage rs ns
      (Just bp) -> Just (n, bp)

checkUpdate :: [Rule] -> Update -> Bool
checkUpdate rs [] = True
checkUpdate rs (n:ns) = (not $ testPageOrder n rs ns) && checkUpdate rs ns

-- the update represented as map so that indicies can be easily swapped
type Index = Int
type Entry = Int
type UpdateMap = MS.Map Entry Index

index :: [a] -> [(Int, a)]
index xs = i' 0 xs
  where i' _ [] = []
        i' i (x:xs) = (i,x) : i' (i+1) xs

makeUpdateMap :: Update -> UpdateMap
makeUpdateMap = MS.fromList . (map swap . index)

fromUpdateMap :: UpdateMap -> Update
fromUpdateMap = (map fst) . (sortOn snd) . MS.toList 

swapUpdateIndicies :: Maybe Rule -> UpdateMap -> UpdateMap
swapUpdateIndicies Nothing mp = mp
swapUpdateIndicies (Just (a,b)) mp =
  let ai = mp ! a
      bi = mp ! b
  in MS.alter (\_ -> Just bi) a (MS.alter (\_ -> Just ai) b mp)

buildCorrectUpdate :: [Rule] -> Update -> Update
buildCorrectUpdate rs u =
  if checkUpdate rs u
  then u
  else let ru = getFirstBadPage rs u
           umap = makeUpdateMap u
           numap = swapUpdateIndicies ru umap
           nu = fromUpdateMap numap
       in buildCorrectUpdate rs nu

main = do
  file <- readFile "input/05/05.txt"
  let (rules, updates) = fromRight ([], []) $ readInputFile file
      incorrectUpdates = filter (not . checkUpdate rules) updates
      fixedUpdates = map (buildCorrectUpdate rules) incorrectUpdates
      middles = mapMaybe getMiddle fixedUpdates
      result = sum middles
  print result