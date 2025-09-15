{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

module Game.Operations where

data Width = W8 | W16

-- レジスタ
data Register (w :: Width) where
  A :: Register 'W8
  B :: Register 'W8
  C :: Register 'W8
  PC :: Register 'W16

-- オペランド
data Operand (w :: Width) where
  Reg :: Register w -> Operand w
  Imm8 :: Word8 -> Operand 'W8
  Imm16 :: Word16 -> Operand 'W16

-- 命令
data Instr where
  LD :: Operand w -> Operand w -> Instr
  ADD :: Operand 'W8 -> Instr
  JP :: Operand 'W16 -> Instr
