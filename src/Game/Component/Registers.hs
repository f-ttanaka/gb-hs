{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module Game.Component.Registers where

import Data.Bits

-- ビット幅
data Width = W8 | W16

-- レジスタ
data Register (w :: Width) where
  A, B, C, D, E, H, L :: Register 'W8
  SP, PC :: Register 'W16

-- オペランド
data Operand (w :: Width) where
  Reg :: Register w -> Operand w
  Imm8 :: Word8 -> Operand 'W8
  Imm16 :: Word16 -> Operand 'W16
  MemHL :: Operand 'W8 -- [HL] の間接参照 (よく使う)

-- 命令セット
data Instr where
  -- LD
  LD :: Operand w -> Operand w -> Instr
  -- ADD A, src
  ADD :: Operand 'W8 -> Instr
  -- JP nn
  JP :: Operand 'W16 -> Instr
  -- INC r
  INC :: Operand 'W8 -> Instr

class Encode instr where
  encode :: instr -> [Word8]

class Decode instr where
  decode :: [Word8] -> Maybe (instr, [Word8])

instance Encode Instr where
  encode (LD (Reg A) (Imm8 x)) = [0x3E, x] -- LD A, n
  encode (LD (Reg B) (Reg C)) = [0x41] -- LD B, C
  encode (ADD (Reg B)) = [0x80] -- ADD A, B
  encode (JP (Imm16 addr)) = [0xC3, lo addr, hi addr]
  encode _ = error "Encoding not implemented"

instance Decode Instr where
  decode (0x3E : x : xs) = Just (LD (Reg A) (Imm8 x), xs)
  decode (0x41 : xs) = Just (LD (Reg B) (Reg C), xs)
  decode (0x80 : xs) = Just (ADD (Reg B), xs)
  decode (0xC3 : l : h : xs) =
    let addr = fromIntegral l + (fromIntegral h `shiftL` 8)
     in Just (JP (Imm16 addr), xs)
  decode _ = Nothing

lo, hi :: Word16 -> Word8
lo = fromIntegral
hi w = fromIntegral (w `shiftR` 8)
