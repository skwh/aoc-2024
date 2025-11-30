module FourB (main) where

-- store map of coords + letters
-- loop through coords and pick only beginnings and ends (X,S)
-- check if the current letter is already a beginning or an end
-- check all of the letters neighbors for the next letter in the sequence
-- follow the neighbors in the same direction to the end
-- if the end of the sequence is reached, store a new pair of beginnings and ends
-- result is cound the number of beginngs / ends (should match)

import qualified Data.Map.Strict as MS
import Data.Maybe

type Coords = (Int, Int)
type Result = [Coords]

type LetterMapEntry = (Coords, Char)

type LetterMap = MS.Map Coords Char

type CoordMap = MS.Map Int [Int]

data Direction
  = North
  | NorthEast
  | East
  | SouthEast
  | South
  | SouthWest
  | West
  | NorthWest
  deriving (Show, Eq, Bounded, Enum)

unsnoc :: [a] -> Maybe ([a], a)
unsnoc as = unsnoc' [] as
  where
    unsnoc' _ [] = Nothing
    unsnoc' ps [a] = Just (ps, a)
    unsnoc' ps (a : as) = unsnoc' (a : ps) as

directions = [North, NorthEast, East, SouthEast, South, SouthWest, West, NorthWest]

coordMapLookup :: Coords -> CoordMap -> Bool
coordMapLookup (x, y) cmap = cml' $ MS.lookup x cmap
  where
    cml' (Just ys) = y `elem` ys
    cml' (Nothing) = False

coordMapInsert :: Coords -> CoordMap -> CoordMap
coordMapInsert (x, y) cmap =
  if coordMapLookup (x, y) cmap
    then cmap
    else MS.insertWith (++) x [y] cmap

coordMapCombine :: Int -> [Int] -> [Coords] -> [Coords]
coordMapCombine x ys p = (map (\y -> (x, y)) ys) ++ p

coordMapEntries :: CoordMap -> [Coords]
coordMapEntries = MS.foldrWithKey coordMapCombine []

makeLinePairs :: String -> Coords -> [LetterMapEntry]
makeLinePairs [] _ = []
makeLinePairs (c : cs) (x, y) = ((x, y), c) : makeLinePairs cs (x + 1, y)

makeLetterMap :: [String] -> LetterMap
makeLetterMap ls = mlm' ls (1,1) MS.empty
  where
    mlm' :: [String] -> Coords -> LetterMap -> LetterMap
    mlm' [] _ lmp = lmp
    mlm' (l : ls) (x, y) lmap = mlm' ls (x, y + 1) (MS.union lmap $ MS.fromList $ makeLinePairs l (x, y))

d :: Coords -> Direction -> Coords
d (x, y) dir =
  case dir of
    North -> (x, y - 1)
    NorthEast -> (x + 1, y - 1)
    East -> (x + 1, y)
    SouthEast -> (x + 1, y + 1)
    South -> (x, y + 1)
    SouthWest -> (x - 1, y + 1)
    West -> (x - 1, y)
    NorthWest -> (x - 1, y - 1)

getNeighborInDirection :: Coords -> LetterMap -> Direction -> Maybe LetterMapEntry
getNeighborInDirection coords lmap dir =
  let neighborCoords = d coords dir
      check (Just c) = Just (neighborCoords, c)
      check (Nothing) = Nothing
   in check $ MS.lookup neighborCoords lmap

getNeighborsInDirection :: Coords -> LetterMap -> Direction -> [LetterMapEntry]
getNeighborsInDirection coords lmap dir =
  case (getNeighborInDirection coords lmap dir) of
    Nothing -> []
    Just r@(newCoords, _) -> r : (getNeighborsInDirection newCoords lmap dir)

getNeighbors :: Coords -> LetterMap -> [LetterMapEntry]
getNeighbors coords lmap = catMaybes $ map (getNeighborInDirection coords lmap) directions

checkMatchAtLocation :: Coords -> LetterMap -> Bool
checkMatchAtLocation loc lmap = 
  let gchr dir = fromMaybe ' ' $ snd <$> getNeighborInDirection loc lmap dir
      tl = gchr NorthWest
      bl = gchr SouthWest
      tr = gchr NorthEast
      br = gchr SouthEast
      dq = any (==' ') [tl, bl, tr, br]
      leftMatch = (tl == 'M' && br == 'S') || (tl == 'S' && br == 'M')
      rightMatch = (tr == 'M' && bl == 'S') || (tr == 'S' && bl == 'M')
  in (not dq) && leftMatch && rightMatch

doMatchingStep :: Coords -> LetterMap -> CoordMap -> CoordMap
doMatchingStep loc lmap ms =
  let currentLetter = MS.lookup loc lmap
      letterMatches = maybe False (== 'A') currentLetter
   in if isNothing currentLetter || not letterMatches
        then ms
        else if checkMatchAtLocation loc lmap
             then coordMapInsert loc ms
             else ms

combineMatches :: [Coords] -> LetterMap -> CoordMap -> CoordMap
combineMatches [] _ ms = ms
combineMatches (loc : locs) lmap ms =
  let result = doMatchingStep loc lmap ms
   in combineMatches locs lmap result

findAllMatches :: LetterMap -> CoordMap -> CoordMap
findAllMatches lmap ms =
  let coordlist = MS.keys lmap
   in combineMatches coordlist lmap ms

main = do
  file <- readFile "input/04/04-calibration.txt"
  let letterMap = makeLetterMap (lines file)
      ms = findAllMatches letterMap MS.empty
      entries = coordMapEntries ms
      size = length entries
  print entries
  print size