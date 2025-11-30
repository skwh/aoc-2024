module SeventeenB (main) where

import qualified Text.Parsec as Parsec
import Text.Parsec.String (Parser)
import Data.Bits
import Data.Word (Word16)
import Debug.Trace (trace)
import Data.Char (toLower)

fromRightStrict :: Either a b -> b
fromRightStrict (Right b) = b
fromRightStrict _ = undefined

toLowerCase :: String -> String
toLowerCase = map toLower

data Operand = Combo Word16 | Literal Word16 | Ignored deriving (Eq, Show)
data Instruction = Adv | Bxl | Bst | Jnz | Bxc | Out | Bdv | Cdv deriving (Eq, Show)

data Operation = Operation Instruction Operand deriving (Eq)

instance Show Operation where
  show (Operation ins op) = (toLowerCase $ show ins) ++ " " ++ (toLowerCase $ show op)

data Computer = Computer {
  registerA :: Int,
  registerB :: Int,
  registerC :: Int,
  iptr :: Int,
  program :: [Word16],
  output :: [Word16]
} deriving (Eq, Show)

intP :: Parser Int
intP = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

word16P :: Parser Word16
word16P = do
  digits <- Parsec.many1 Parsec.digit
  return $ read digits

registerAP :: Parser Int
registerAP = do
  Parsec.string "Register A: "
  value <- intP
  Parsec.endOfLine
  return value

registerBP :: Parser Int
registerBP = do
  Parsec.string "Register B: "
  value <- intP
  Parsec.endOfLine
  return value

registerCP :: Parser Int
registerCP = do
  Parsec.string "Register C: "
  value <- intP
  Parsec.endOfLine
  return value

programP :: Parser [Word16]
programP = do
  Parsec.string "Program: "
  values <- Parsec.sepBy1 word16P (Parsec.char ',')
  return values

inputP = do
  aValue <- registerAP
  bValue <- registerBP
  cValue <- registerCP
  Parsec.endOfLine
  program <- programP
  Parsec.eof
  return Computer {
    registerA = aValue,
    registerB = bValue,
    registerC = cValue,
    iptr = 0,
    program = program,
    output = []
  }

parseInputFile = Parsec.parse inputP "(source)"

operandToValue :: Computer -> Operand -> Word16
operandToValue cp (Combo 0) = 0
operandToValue cp (Combo 1) = 1
operandToValue cp (Combo 2) = 2
operandToValue cp (Combo 3) = 3
operandToValue cp (Combo 4) = fromIntegral $ registerA cp
operandToValue cp (Combo 5) = fromIntegral $ registerB cp
operandToValue cp (Combo 6) = fromIntegral $ registerC cp
operandToValue cp (Combo 7) = undefined
operandToValue _ (Literal a) = a
operandToValue _ (Ignored) = 0
operandToValue _ _ = undefined

parseInstruction :: Word16 -> Word16 -> Operation
parseInstruction 0 op = Operation Adv (Combo op)
parseInstruction 1 op = Operation Bxl (Literal op)
parseInstruction 2 op = Operation Bst (Combo op)
parseInstruction 3 op = Operation Jnz (Literal op)
parseInstruction 4 op = Operation Bxc (Ignored)
parseInstruction 5 op = Operation Out (Combo op)
parseInstruction 6 op = Operation Bdv (Combo op)
parseInstruction 7 op = Operation Cdv (Combo op)
parseInstruction _ _ = undefined

doOperation :: Operation -> Computer -> Computer
doOperation (Operation ins op) cp =
  case ins of
    Adv -> cp {
      registerA = shift (registerA cp) negShiftVal,
      iptr = nxtptr
    }
    Bxl -> cp {
      registerB = (registerB cp) `xor` (fromIntegral opval),
      iptr = nxtptr
    }
    Bst -> cp {
      registerB = fromIntegral $ opval `mod` 8,
      iptr = nxtptr
    }
    Jnz -> if (registerA cp) == 0
           then cp {
            iptr = nxtptr
           }
           else cp {
              iptr = fromIntegral opval
           }
    Bxc -> cp {
      registerB = (registerB cp) `xor` (registerC cp),
      iptr = nxtptr
    }
    Out -> cp {
      output = (output cp) ++ [opval `mod` 8],
      iptr = nxtptr
    }
    Bdv -> cp {
      registerB = shift (registerA cp) negShiftVal,
      iptr = nxtptr
    }
    Cdv -> cp {
      registerC = shift (registerA cp) negShiftVal,
      iptr = nxtptr
    }
  where opval = operandToValue cp op
        negShiftVal = -(fromIntegral opval)
        nxtptr = (iptr cp) + 2


runComputer :: Computer -> Computer
runComputer cp = 
  if mustHalt
  then cp
  else trace (show nextIns) runComputer (doOperation nextIns cp)
    where mustHalt = (iptr cp) >= fromIntegral (length $ program cp) - 1
          nextOp = (program cp) !! (fromIntegral $ iptr cp)
          nextOpcode = (program cp) !! (1 + (fromIntegral $ iptr cp))
          nextIns = parseInstruction nextOp nextOpcode

checkProgram :: Computer -> Bool
checkProgram cp = (output finalCp) == (program finalCp)
  where finalCp = runComputer cp

main = do
  file <- readFile "input/17/17-calibration2.txt"
  let initialComputer = fromRightStrict $ parseInputFile file
      finalComputer = runComputer (initialComputer { registerA = 117440 })
  print finalComputer