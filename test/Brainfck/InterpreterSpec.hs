-- | O que este spec espera de 'Brainfck.Interpreter':
--
-- > data Step
-- >   = Continue ProgramState              -- executou uma instrução sem efeito
-- >   | Emit Word8 ProgramState            -- '.': byte a escrever e próximo estado
-- >   | AwaitInput (Word8 -> ProgramState) -- ',': recebe o byte lido, dá o próximo estado
-- >   | Halted ProgramState                -- fim do programa
-- >
-- > step    :: ProgramState -> Step          -- puro
-- > runPure :: [Word8] -> Program -> [Word8] -- entrada -> saída; EOF é lido como 0
--
-- Nos estados devolvidos por 'Continue', 'Emit' e 'AwaitInput', o ip já
-- aponta para a próxima instrução.
module Brainfck.InterpreterSpec (spec) where

import Data.Char (chr, ord)
import Data.Word (Word8)

import Generators
import SpecHelper

import Brainfck.Interpreter
import Brainfck.ProgramState

run :: String -> [Word8] -> [Word8]
run src input = runPure input (unsafeParse src)

runString :: String -> String -> String
runString src input =
  map (chr . fromIntegral) (run src (map (fromIntegral . ord) input))

stepName :: Step -> String
stepName (Continue _) = "Continue"
stepName (Emit _ _) = "Emit"
stepName (AwaitInput _) = "AwaitInput"
stepName (Halted _) = "Halted"

unexpected :: String -> Step -> Expectation
unexpected expected actual =
  expectationFailure ("esperava " ++ expected ++ ", obteve " ++ stepName actual)

stepSource :: String -> Step
stepSource = step . initializeProgram . unsafeParse

helloWorld :: String
helloWorld =
  "++++++++[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++."

spec :: Spec
spec = describe "Brainfck.Interpreter" $ do
  describe "step" $ do
    it "para quando o programa é vazio" $
      case stepSource "" of
        Halted _ -> pure ()
        other -> unexpected "Halted" other

    it "para depois da última instrução" $
      case stepSource "+" of
        Continue st -> case step st of
          Halted _ -> pure ()
          other -> unexpected "Halted" other
        other -> unexpected "Continue" other

    it "executa '+' e avança o ip" $
      case stepSource "+" of
        Continue st -> do
          getData st `shouldBe` 1
          getIp st `shouldBe` 1
        other -> unexpected "Continue" other

    it "pede para escrever a célula atual em '.'" $
      case stepSource "." of
        Emit byte st -> do
          byte `shouldBe` 0
          getIp st `shouldBe` 1
        other -> unexpected "Emit" other

    prop "pede um byte em ',' e o grava na célula atual" $ \x ->
      case stepSource "," of
        AwaitInput k -> do
          getData (k x) `shouldBe` x
          getIp (k x) `shouldBe` 1
        other -> unexpected "AwaitInput" other

  describe "runPure" $ do
    it "não produz saída para o programa vazio" $
      run "" [] `shouldBe` []

    prop "'+' repetido n vezes e '.' escreve n módulo 256" $
      forAll (choose (0, 600)) $ \n ->
        run (replicate n '+' ++ ".") [] === [fromIntegral n]

    it "'-' numa célula zerada dá 255" $
      run "-." [] `shouldBe` [255]

    prop "',.' ecoa um byte" $ \x ->
      run ",." [x] === [x]

    prop "lê a entrada em ordem" $ \xs ->
      run (concat (replicate (length xs) ",.")) xs === xs

    it "lê 0 quando a entrada acaba (EOF)" $
      run ",." [] `shouldBe` [0]

    it "'>' e '<' escolhem a célula escrita" $
      run "+>++>+++<." [] `shouldBe` [2]

    context "laços" $ do
      it "pula o laço quando a célula é zero" $
        run "[.]+." [] `shouldBe` [1]

      prop "'[-]' zera a célula" $ \x ->
        run ",[-]." [x] === [0]

      prop "'[->+<]' move o valor para a célula seguinte" $ \x ->
        run ",[->+<]>." [x] === [x]

      prop "laços aninhados multiplicam" $
        forAll ((,) <$> choose (0, 30) <*> choose (0, 30)) $ \(a, b) ->
          run ",>,<[>[->+>+<<]>>[-<<+>>]<<<-]>>." [a, b] === [a * b]

      prop "',[.,]' copia a entrada até o EOF" $
        forAll (listOf (choose (1, 255))) $ \xs ->
          run ",[.,]" xs === xs

    it "executa o Hello World" $
      runString helloWorld "" `shouldBe` "Hello World!\n"

    it "ignora comentários no código-fonte" $
      run "+ soma um\n>++ dois na seguinte\n< volta e escreve ." [] `shouldBe` [1]
