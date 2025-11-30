module Four (main) where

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

beInsert :: Coords -> Coords -> (CoordMap, CoordMap) -> (CoordMap, CoordMap, Maybe (Coords, Coords))
beInsert begin end (bmap, emap) =
  if beginIsEnd && endIsBegin -- prevent a word from being counted twice forwards and backwards
    then (bmap, emap, Nothing)
    else
      let nbmap = coordMapInsert begin bmap
          nemap = coordMapInsert end emap
       in (nbmap, nemap, Just (begin, end))
  where
    beginIsEnd = coordMapLookup begin emap
    endIsBegin = coordMapLookup end bmap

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

checkMatchInDirection :: Coords -> LetterMap -> Direction -> Maybe Coords
checkMatchInDirection coords lmap dir =
  let neighbors = take 3 $ getNeighborsInDirection coords lmap dir
      end = fst <$> snd <$> unsnoc neighbors
      nls = map snd neighbors
      fl = fromMaybe ' ' $ MS.lookup coords lmap
   in case (fl : nls) of
        "XMAS" -> end
        "SAMX" -> end
        _ -> Nothing

doInsertionStep :: Coords -> [Coords] -> (CoordMap, CoordMap, [(Coords, Coords)]) -> (CoordMap, CoordMap, [(Coords, Coords)])
doInsertionStep _ [] cmps = cmps
doInsertionStep start (e : es) (bmap, emap, rs) =
  let (nbs, nes, mr) = beInsert start e (bmap, emap)
      r = maybeToList mr
  in doInsertionStep start es $ (nbs, nes, r ++ rs)

doMatchingStep :: Coords -> LetterMap -> (CoordMap, CoordMap, [(Coords, Coords)]) -> (CoordMap, CoordMap, [(Coords, Coords)])
doMatchingStep loc lmap cmaps =
  let currentLetter = MS.lookup loc lmap
      letterMatches = maybe False (== 'X') currentLetter || maybe False (== 'S') currentLetter
   in if isNothing currentLetter || not letterMatches
        then cmaps
        else
          let endMatches = catMaybes $ map (checkMatchInDirection loc lmap) directions
           in doInsertionStep loc endMatches cmaps

combineMatches :: [Coords] -> LetterMap -> (CoordMap, CoordMap, [(Coords, Coords)]) -> (CoordMap, CoordMap, [(Coords, Coords)])
combineMatches [] _ cmaps = cmaps
combineMatches (loc : locs) lmap cmaps =
  let result = doMatchingStep loc lmap cmaps
   in combineMatches locs lmap result

findAllMatches :: LetterMap -> (CoordMap, CoordMap) -> (CoordMap, CoordMap, [(Coords, Coords)])
findAllMatches lmap (bs, es) =
  let coordlist = MS.keys lmap
   in combineMatches coordlist lmap (bs, es, [])



main = do
  file <- readFile "input/04/04.txt"
  let letterMap = makeLetterMap (lines file)
      (br, er, rs) = findAllMatches letterMap (MS.empty, MS.empty)
      size = length rs
  print rs
  print size