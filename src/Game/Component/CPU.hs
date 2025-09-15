{-# LANGUAGE TemplateHaskell #-}

module Game.Component.CPU where

import Control.Lens
import Data.Vector qualified as V

data CPUState = CPUState
  { __regA :: Word8
  , __regB :: Word8
  , __regC :: Word8
  , __pc :: Word16
  , __mem :: V.Vector Word8 -- 64KB
  }
  deriving (Show)
makeLenses ''CPUState

type CPU = State CPUState
