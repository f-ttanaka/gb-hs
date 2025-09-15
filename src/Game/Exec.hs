module Game.Exec where

import Control.Lens
import Data.Bits
import Data.Vector qualified as V
import Game.Component.CPU
import Game.Operations

decode :: [Word8] -> Maybe (Instr, [Word8])
decode (0x3E : x : xs) = Just (LD (Reg A) (Imm8 x), xs) -- LD A, n
decode (0x06 : x : xs) = Just (LD (Reg B) (Imm8 x), xs) -- LD B, n
decode (0x80 : xs) = Just (ADD (Reg B), xs) -- ADD A, B
decode (0xC3 : lo : hi : xs) =
  let addr = fromIntegral lo + (fromIntegral hi `shiftL` 8)
   in Just (JP (Imm16 addr), xs)
decode _ = Nothing

exec :: Instr -> CPU ()
exec (LD (Reg A) (Imm8 x)) = _regA .= x
exec (LD (Reg B) (Imm8 x)) = _regB .= x
exec (ADD (Reg B)) = do
  a <- use _regA
  b <- use _regB
  _regA .= (a + b)
exec (JP (Imm16 addr)) = _pc .= addr
exec _ = error "Unimplemented"

step :: CPU ()
step = do
  -- s <- get
  pcVal <- use _pc
  mem <- use _mem
  let
    byte0 = mem V.! fromIntegral pcVal
    rest = V.toList (V.drop (fromIntegral pcVal + 1) mem)
  case decode (byte0 : rest) of
    Just (instr, consumed) -> do
      exec instr
      _pc += fromIntegral (1 + length consumed)
    -- modify $ \s' -> s'{pc = pc s' + fromIntegral (1 + length consumed)}
    Nothing -> error $ toText ("Unknown opcode at PC=" ++ show pcVal)

runCPU :: CPU ()
runCPU = replicateM_ 10 step -- とりあえず10ステップだけ

prog :: [Word8]
prog =
  [ 0x3E
  , 0x05 -- LD A, 5
  , 0x06
  , 0x03 -- LD B, 3
  , 0x80 -- ADD A, B
  , 0xC3
  , 0x00
  , 0x00 -- JP 0000h
  ]

initialCPU :: CPUState
initialCPU =
  CPUState
    { __regA = 0
    , __regB = 0
    , __regC = 0
    , __pc = 0
    , __mem = V.fromList (prog ++ replicate (0x10000 - length prog) 0)
    }

runExec :: IO ()
runExec = do
  let finalState = execState runCPU initialCPU
  print finalState
