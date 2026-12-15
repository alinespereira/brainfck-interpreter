module Brainfck.Program
  ( Instruction (..),
    Program (..),
    getJump,
    parseProgram,
    toChar,
  )
where

import Control.Monad (foldM)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (mapMaybe)
import Data.Sequence (Seq)
import qualified Data.Sequence as S (fromList)
import Text.Printf (printf)

data Instruction
  = Increment
  | Decrement
  | Input
  | Output
  | JumpForward
  | JumpBackward
  | LoopStart
  | LoopEnd
  deriving (Eq, Show)

toChar :: Instruction -> Char
toChar Increment = '+'
toChar Decrement = '-'
toChar Input = ','
toChar Output = '.'
toChar LoopStart = '['
toChar LoopEnd = ']'
toChar JumpForward = '>'
toChar JumpBackward = '<'

fromChar :: Char -> Maybe Instruction
fromChar '+' = Just Increment
fromChar '-' = Just Decrement
fromChar ',' = Just Input
fromChar '.' = Just Output
fromChar '[' = Just LoopStart
fromChar ']' = Just LoopEnd
fromChar '>' = Just JumpForward
fromChar '<' = Just JumpBackward
fromChar _ = Nothing

data Program = Program {getInstructions :: Seq Instruction, getJumps :: IntMap Int}
  deriving (Eq, Show)

getJump :: Program -> Int -> Int
getJump (Program _ jumpMap) pos = jumpMap IntMap.! pos

parseProgram :: String -> Either String Program
parseProgram src = do
  let instructions = mapMaybe fromChar src
  jumps <- matchBrackets instructions
  pure (Program (S.fromList instructions) jumps)

type Acc = ([Int], IntMap Int)

matchBrackets :: [Instruction] -> Either String (IntMap Int)
matchBrackets instructions = do
  (stack, jumps) <- foldM go ([], IntMap.empty) (zip [0 ..] instructions)
  case stack of
    [] -> Right jumps
    (i : _) -> Left $ printf "unmatched [ at position %d" i
  where
    go :: Acc -> (Int, Instruction) -> Either String Acc
    go (stack, jumps) (i, LoopStart) = Right (i : stack, jumps)
    go ([], _) (i, LoopEnd) = Left $ printf "unmatched ] at position %d" i
    go (s : stack, jumps) (i, LoopEnd) = Right (stack, IntMap.insert s i $ IntMap.insert i s jumps)
    go acc _ = Right acc
