{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module Brainfck.ProgramState where

import Brainfck.Program
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, (><))
import qualified Data.Sequence as S
import Data.Word (Word8)

type Mem = Word8

data ProgramState = ProgramState
  { getProgram :: Program,
    getIp :: Int,
    dataPointer :: Int,
    memory :: Seq Mem,
    isHalt :: Bool
  }
  deriving (Eq, Show)

pattern DataPointer :: Int -> Seq Mem -> ProgramState
pattern DataPointer d m <- ProgramState _ _ d m _

pattern InstructionPointer :: Seq Instruction -> Int -> ProgramState
pattern InstructionPointer is ip <- ProgramState (Program is _) ip _ _ _

halt :: ProgramState -> ProgramState
halt p = p {isHalt = True}

increment :: (Num a) => a -> a
increment x = x + 1

decrement :: (Num a) => a -> a
decrement x = x - 1

jumpForward :: ProgramState -> ProgramState
jumpForward = updateDataPointerWith increment

jumpBackward :: ProgramState -> ProgramState
jumpBackward = updateDataPointerWith (max 0 . decrement)

incrementData :: ProgramState -> ProgramState
incrementData = updateMemoryWith increment

decrementData :: ProgramState -> ProgramState
decrementData = updateMemoryWith decrement

incrementIp :: ProgramState -> ProgramState
incrementIp = updateIpWith increment

setIp :: Int -> ProgramState -> ProgramState
setIp ip = updateIpWith (const ip)

previousInstruction :: ProgramState -> ProgramState
previousInstruction = updateIpWith decrement

getData :: ProgramState -> Mem
getData (DataPointer d m) = fromMaybe 0 (S.lookup d m)

setData :: Mem -> ProgramState -> ProgramState
setData x st@(DataPointer d m) = st {memory = m'}
  where
    m' = S.update d x m

getInstruction :: ProgramState -> Maybe Instruction
getInstruction (InstructionPointer is ip) =
  S.lookup ip is

updateDataPointerWith :: (Int -> Int) -> ProgramState -> ProgramState
updateDataPointerWith f st@(DataPointer d m) =
  let d' = f d
      dd = max 0 (d' + 1 - length m)
      m' = m >< S.replicate dd 0
   in st {dataPointer = d', memory = m'}

updateMemoryWith :: (Mem -> Mem) -> ProgramState -> ProgramState
updateMemoryWith f st@(DataPointer d m) =
  st {memory = S.adjust f d m}

updateIpWith :: (Int -> Int) -> ProgramState -> ProgramState
updateIpWith f st@(InstructionPointer _ ip) =
  st {getIp = f ip}
