module TwentyFifteenThree (main) where

import qualified Data.Map.Strict as MS

type Coords = (Int, Int)
type SantaMap = MS.Map Coords Int

data Dir = N | S | E | W deriving (Eq, Show)

visitHouse :: Coords -> SantaMap -> SantaMap
visitHouse k sm = MS.insertWith (+) k 1 sm

moveDir :: Coords -> Dir -> Coords
moveDir (x,y) d =
  case d of
    N -> (x, y+1)
    S -> (x, y-1)
    E -> (x+1, y)
    W -> (x-1, y)

charToDir :: Char -> Dir
charToDir '^' = N
charToDir '>' = E
charToDir '<' = W
charToDir 'v' = S
charToDir _ = undefined
    
followDirections :: String -> Coords -> SantaMap -> SantaMap
followDirections [] _ sm = sm
followDirections (c:cs) cc sm = followDirections cs newCoords (visitHouse newCoords sm)
  where newCoords = moveDir cc (charToDir c)

main = do
  file <- readFile "input/2015/03/03.txt"
  let result = followDirections file (0,0) (visitHouse (0,0) MS.empty)
  print $ length $ MS.toList result