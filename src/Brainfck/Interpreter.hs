module Brainfck.Interpreter where

import Brainfck.Program
import Brainfck.ProgramState
import qualified Data.Sequence as S
import Data.Word (Word8)

-- type ProgramStateT = StateT ProgramState IO

data Step
  = Continue ProgramState
  | Emit Word8 ProgramState
  | AwaitInput (Mem -> ProgramState)
  | Halted ProgramState

instance Show Step where
  show (Continue st) = "Continue (" ++ show st ++ ")"
  show (Emit b st) = "Emit " ++ show b ++ " (" ++ show st ++ ")"
  show (AwaitInput _) = "AwaitInput (Word8 -> ProgramState)"
  show (Halted st) = "Halted (" ++ show st ++ ")"

initializeProgram :: Program -> ProgramState
initializeProgram p =
  ProgramState
    { getProgram = p,
      getIp = 0,
      dataPointer = 0,
      memory = S.singleton 0,
      isHalt = S.null . getInstructions $ p
    }

runPure :: [Word8] -> Program -> [Word8]
runPure input program = go input state []
  where
    state = initializeProgram program
    go :: [Word8] -> ProgramState -> [Word8] -> [Word8]
    go input' state' output =
      case step state' of
        Halted _ -> reverse output
        Continue state'' -> go input' state'' output
        Emit word state'' -> go input' state'' (word : output)
        AwaitInput f -> case input' of
          x : xs -> go xs (f x) output
          [] -> go input' (f 0) output

step :: ProgramState -> Step
step st = case getInstruction st of
  Nothing -> Halted (halt st)
  Just Increment -> next incrementData
  Just Decrement -> next decrementData
  Just JumpForward -> next jumpForward
  Just JumpBackward -> next jumpBackward
  Just Input -> AwaitInput (\w -> incrementIp (setData w st))
  Just Output -> Emit (getData st) (incrementIp st)
  Just LoopStart ->
    let program = getProgram st
        currentData = getData st
        loopStart = getIp st
        loopEnd = getJump program loopStart
        st' = if currentData == 0 then setIp loopEnd st else st
     in Continue (incrementIp st')
  Just LoopEnd ->
    let program = getProgram st
        currentData = getData st
        loopEnd = getIp st
        loopStart = getJump program loopEnd
        st' = if currentData /= 0 then setIp loopStart st else st
     in Continue (incrementIp st')
  where
    next f = Continue (incrementIp (f st))
