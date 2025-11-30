module Eight (main) where

import qualified Data.Map.Strict as MS

type Coords = (Int, Int)

data Cell = Empty | Antenna Char | Antinode deriving (Eq)

readCell :: Char -> Cell
readCell '.' = Empty
readCell '#' = Antinode
readCell c = Antenna c

instance Show Cell where
  show Empty = "."
  show Antinode = "#"
  show (Antenna c) = [c]

isAntenna Empty = False
isAntenna Antinode = False
isAntenna (Antenna _) = True
isAntenna _ = False

type AntennaMap = MS.Map Coords Cell

makeLinePairs [] _ = []
makeLinePairs (c : cs) (x, y) = ((x, y), c) : makeLinePairs cs (x + 1, y)

makeMap ccs = m' ccs (0,0) MS.empty
  where m' [] _ mp = mp
        m' (c : cs) (x, y) mp = 
          m' cs (x, y + 1) (MS.union mp $ MS.fromList $ makeLinePairs c (x,y))

getAntennas :: AntennaMap -> [(Coords, Cell)]
getAntennas = MS.toList . MS.filter (isAntenna)


checkGrid :: AntennaMap -> Int
checkGrid grid = undefined

main = do
  file <- readFile "input/08/08-calibration-1.txt"
  let mp = makeMap (lines file)