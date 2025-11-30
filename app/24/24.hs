module TwentyFour (main) where

import qualified Data.Map.Strict as MS
import qualified Text.Parsec as Parsec
import Text.Parsec (try, (<|>))
import Text.Parsec.String (Parser)
import Data.Bits
import Data.Either (fromRight)
import Data.Maybe
import Data.Word (Word32)

data WireType = Input | Output | Intermediate deriving (Eq, Show)
data Wire = Wire WireType String deriving (Eq, Show)
data Operation = AND | OR | XOR deriving (Eq, Show)

andP :: Parser Operation
andP = do
  Parsec.string "AND"
  return AND

orP = do
  Parsec.string "OR"
  return OR

xorP = do
  Parsec.string "XOR"
  return XOR

data Gate = Gate {
  a :: Wire,
  b :: Wire,
  op :: Operation,
  out :: Wire
} deriving (Eq, Show)

iwireP :: Parser Wire
iwireP = do
  Parsec.char 'x'
  id <- Parsec.many1 Parsec.alphaNum
  return $ Wire Input ('x':id)

owireP :: Parser Wire
owireP = do
  Parsec.char 'y'
  id <- Parsec.many1 Parsec.alphaNum
  return $ Wire Output ('y':id)

gwireP :: Parser Wire
gwireP = do
  id <- Parsec.many1 Parsec.alphaNum
  return $ Wire Intermediate id

wireP :: Parser Wire
wireP = iwireP <|> owireP <|> gwireP

trueP :: Parser Bool
trueP = do
  Parsec.char '1'
  return True

falseP = do
  Parsec.char '0'
  return False

valP = trueP <|> falseP
  
regP :: Parser (Wire, Maybe Bool)
regP = do
  wire <- wireP
  Parsec.string ": "
  val <- valP
  return (wire, Just val)

opP :: Parser Operation
opP = try andP <|> try orP <|> xorP

gateP :: Parser Gate
gateP = do
  a <- wireP
  Parsec.space
  op <- opP
  Parsec.space
  b <- wireP
  Parsec.string " -> "
  out <- wireP
  return Gate {
    a=a,
    b=b,
    op=op,
    out=out
  }

regsP :: Parser [(Wire, Maybe Bool)]
regsP = do
  regs <- Parsec.sepEndBy1 regP Parsec.newline
  Parsec.newline
  return regs

gatesP :: Parser [Gate]
gatesP = Parsec.sepBy1 gateP Parsec.newline
  
inputP = do
  regs <- regsP
  gates <- gatesP
  Parsec.eof
  return (regs, gates)

parseInputFile = Parsec.parse inputP "(source)"

showWireValue :: Maybe Bool -> String
showWireValue (Just True) = "1"
showWireValue (Just False) = "0"
showWireValue Nothing = "X"

type WireValueMap = MS.Map String (Maybe Bool)

makeValueMap :: [(Wire, Maybe Bool)] -> WireValueMap
makeValueMap vs = MS.fromList ns
  where ns = map (\((Wire _ name), v) -> (name, v)) vs

addIntermediateValues :: [Gate] -> WireValueMap -> WireValueMap
addIntermediateValues [] mp = mp
addIntermediateValues (g:gs) mp = addIntermediateValues gs updatedMp
  where (Wire _ aName) = a g
        (Wire _ bName) = b g
        (Wire _ outName) = out g
        updatedMp = MS.union mp $ MS.fromList [(aName, Nothing), (bName, Nothing), (outName, Nothing)]

operate :: Operation -> Bool -> Bool -> Bool
operate op x y =
  case op of
    AND -> (.&.) x y
    OR -> (.|.) x y
    XOR -> xor x y

doOperation :: Gate -> WireValueMap -> Maybe WireValueMap
doOperation g mp =
  let (Wire _ aId) = a g
      (Wire _ bId) = b g
      aV = fromJust $ MS.lookup aId mp
      bV = fromJust $ MS.lookup bId mp
      result = operate (op g) (fromJust aV) (fromJust bV)
      (Wire _ rId) = out g
      updatedMap = MS.adjust (\_ -> Just result) rId mp
  in if (isNothing aV || isNothing bV)
     then Nothing
     else Just updatedMap

evaluateGates :: [Gate] -> WireValueMap -> WireValueMap
evaluateGates [] mp = mp
evaluateGates (g:gs) mp =
  let result = doOperation g mp
  in case doOperation g mp of
    (Just nmp) -> evaluateGates gs nmp
    Nothing -> evaluateGates (gs ++ [g]) mp

startsWith :: Char -> String -> Bool
startsWith _ [] = False
startsWith l (c:cs) = l == c

getOutputWires :: WireValueMap -> [(String, Maybe Bool)]
getOutputWires mp = MS.toAscList $ MS.filterWithKey (\k _ -> startsWith 'z' k) mp

getOutputValues :: WireValueMap -> String
getOutputValues = concatMap (showWireValue . snd) . getOutputWires

bin2Int :: String -> Int
bin2Int s = b' 0 s
  where b' :: Int -> String -> Int
        b' _ [] = 0
        b' i (c:cs) = ((read [c]) * (2^i)) + b' (i+1) cs

main = do
  file <- readFile "input/24/24.txt"
  let (regs, gates) = fromRight ([], []) $ parseInputFile file
      valueMap = addIntermediateValues gates (makeValueMap regs)
      result = evaluateGates gates valueMap
      strValue = getOutputValues result
      numVal = bin2Int strValue
  print strValue
  print numVal