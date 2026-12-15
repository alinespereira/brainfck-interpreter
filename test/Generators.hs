-- | Geradores compartilhados pelos specs.
--
-- Os geradores usam só a API pública ('parseProgram', 'initializeProgram' e
-- as transições de 'ProgramState'), então continuam valendo mesmo que a
-- representação interna de 'Program' ou 'ProgramState' mude.
module Generators
  ( simpleInstructionChars
  , balancedProgramGen
  , unbalancedProgramGen
  , commentGen
  , withComments
  , programStateGen
  , unsafeParse
  , applyN
  ) where

import Data.Char (chr)
import Test.QuickCheck

import Brainfck.Interpreter (initializeProgram)
import Brainfck.Program (Program, parseProgram)
import Brainfck.ProgramState

-- | Instruções que não são colchetes.
simpleInstructionChars :: [Char]
simpleInstructionChars = "+-<>.,"

instructionChars :: [Char]
instructionChars = "[]" ++ simpleInstructionChars

-- | Código-fonte válido, com colchetes balanceados (pode ser vazio).
balancedProgramGen :: Gen String
balancedProgramGen = sized go
  where
    go :: Int -> Gen String
    go n
      | n <= 0 = pure ""
      | otherwise = frequency
          [ (1, pure "")
          , (6, (:) <$> elements simpleInstructionChars <*> go (n - 1))
          , (1, do
                k <- choose (0, n `div` 2)
                inner <- go k
                rest <- go (n - k - 1)
                pure ("[" ++ inner ++ "]" ++ rest))
          ]

-- | Código-fonte válido em tudo, exceto por um colchete a mais (aberto ou
-- fechado) inserido numa posição qualquer.
unbalancedProgramGen :: Gen String
unbalancedProgramGen = do
  src <- balancedProgramGen
  bracket <- elements "[]"
  i <- choose (0, length src)
  let (before, after) = splitAt i src
  pure (before ++ [bracket] ++ after)

-- | Caracteres que não são instruções: o Brainfuck os trata como comentário.
commentChars :: [Char]
commentChars = filter (`notElem` instructionChars) (map chr [0 .. 127])

-- | Comentário não vazio, formado só por caracteres que não são instruções.
commentGen :: Gen String
commentGen = do
  size <- choose (1, 50)
  vectorOf size (elements commentChars)

-- | Espalha comentários (possivelmente vazios) antes, entre e depois das
-- instruções do código-fonte, sem mudar a ordem delas.
withComments :: String -> Gen String
withComments src = do
  pieces <- vectorOf (length src + 1) (oneof [pure "", commentGen])
  pure (concat (zipWith (++) pieces (map pure src ++ [""])))

-- | Um estado "qualquer": parte de um programa aleatório e aplica uma
-- sequência aleatória de movimentos do ponteiro e alterações de células.
programStateGen :: Gen ProgramState
programStateGen = do
  src <- balancedProgramGen
  ops <- listOf (elements [jumpForward, jumpBackward, incrementData, decrementData])
  pure (foldr ($) (initializeProgram (unsafeParse src)) ops)

-- | Faz o parse ou derruba o teste. Só para código-fonte que sabemos ser válido.
unsafeParse :: String -> Program
unsafeParse src = either (error . ("unsafeParse: " ++)) id (parseProgram src)

applyN :: Int -> (a -> a) -> a -> a
applyN n f = (!! n) . iterate f
