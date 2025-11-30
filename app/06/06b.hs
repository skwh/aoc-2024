module SixB (main) where

import qualified Data.Map.Strict as MS
import Data.Maybe
import Data.List (find, groupBy)

data Direction = North | South | East | West | None deriving (Eq, Show)
data Cell = Open | Block | Guard | Visited Direction | Invalid deriving (Eq)
type Coords = (Int,Int)

type GuardMap = MS.Map Coords Cell

instance Show Direction where
  show North = "|"
  show South = "|"
  show East  = "-"
  show West  = "-"

instance Show Cell where
  show Open = "."
  show Block = "#"
  show Guard = "^"
  show (Visited a) = show a

readCell :: Char -> Maybe Cell
readCell '.' = Just Open
readCell '#' = Just Block
readCell '^' = Just Guard
readCell 'X' = Just (Visited None)
readCell '|' = Just (Visited North)
readCell '-' = Just (Visited West)
readCell _ = Nothing

readCells :: String -> [Cell]
readCells = mapMaybe readCell

showCells :: [Cell] -> String
showCells = concatMap show

showLines :: [[Cell]] -> IO ()
showLines = putStr . unlines . (map showCells)

showMapLine :: [(Coords, Cell)] -> [Cell]
showMapLine = map snd

showMap :: GuardMap -> IO ()
showMap mp = showLines $ map showMapLine $ groupBy (\((ax, ay), _) ((bx, by), _) -> ax == bx) $ MS.toList mp

nextCoords (x,y) dir =
  case dir of
    North -> (x, y-1)
    South -> (x, y+1)
    East  -> (x+1, y)
    West  -> (x-1, y)
checkNextStep :: Coords -> Direction -> GuardMap -> Maybe (Coords, Direction)
checkNextStep loc dir mp =
  let nextCoord = nextCoords loc dir
      nextCell = fromMaybe Invalid $ MS.lookup nextCoord mp
      turnDir = makeTurn dir
  in case nextCell of
      Open      -> Just (nextCoord, dir)
      Visited _ -> Just (nextCoord, dir)
      Guard     -> Just (nextCoord, dir)
      Block     -> Just (nextCoords loc turnDir, turnDir)
      Invalid   -> Nothing

makeTurn North = East
makeTurn East = South
makeTurn South = West
makeTurn West = North

makeLinePairs [] _ = []
makeLinePairs (c : cs) (x, y) = ((x, y), c) : makeLinePairs cs (x + 1, y)

makeGuardMap :: [[Cell]] -> GuardMap
makeGuardMap ccs = m' ccs (0,0) MS.empty
  where m' ::  [[Cell]] -> Coords -> GuardMap -> GuardMap
        m' [] _ mp = mp
        m' (c : cs) (x, y) mp = 
          m' cs (x, y + 1) (MS.union mp $ MS.fromList $ makeLinePairs c (x,y))

findStartPos mp = fst <$> (find ((==Guard) . snd) . MS.toList) mp

markVisited :: Coords -> Int -> GuardMap -> GuardMap
markVisited coords step mp = MS.adjust (\_ -> Visited step) coords mp

doGuardStep :: (Int, Coords, Direction) -> GuardMap -> GuardMap
doGuardStep (step, loc, dir) mp =
  case (checkNextStep loc dir mp) of
    Nothing -> mp
    Just (nloc, ndir) -> doGuardStep (step+1, nloc, ndir) (markVisited loc step mp)

main = do
  file <- readFile "input/06/06-calibration.txt"
  let cells = map readCells (lines file)
      guardMap = makeGuardMap cells
      startPos = fromMaybe (-1, -1) $ findStartPos guardMap
      finalMap = doGuardStep (0, startPos, North) guardMap
  showMap finalMap
