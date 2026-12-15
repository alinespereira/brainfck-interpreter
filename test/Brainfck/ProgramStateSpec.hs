-- | O que este spec espera de 'Brainfck.ProgramState':
--
-- * @ProgramState@ deriva @Eq@ e @Show@;
-- * as células são 'Word8' (@getData :: ProgramState -> Word8@,
--   @setData :: Word8 -> ProgramState -> ProgramState@) e dão a volta
--   (255 + 1 == 0, 0 - 1 == 255);
-- * @jumpBackward@ na célula 0 mantém o ponteiro em 0 (o ponteiro nunca fica
--   negativo).
module Brainfck.ProgramStateSpec (spec) where

import Generators
import SpecHelper

import Brainfck.Interpreter (initializeProgram)
import Brainfck.Program (Instruction (..))
import Brainfck.ProgramState

spec :: Spec
spec = describe "Brainfck.ProgramState" $ do
  describe "initializeProgram" $ do
    it "começa com ip, ponteiro de dados e célula zerados" $ do
      let st = initializeProgram (unsafeParse "+")
      getIp st `shouldBe` 0
      dataPointer st `shouldBe` 0
      getData st `shouldBe` 0
      isHalt st `shouldBe` False

    it "começa parado quando o programa é vazio" $
      isHalt (initializeProgram (unsafeParse "")) `shouldBe` True

  describe "getData / setData" $ do
    prop "getData devolve o valor gravado por setData" $
      forAll programStateGen $ \st x ->
        getData (setData x st) === x

    prop "a última escrita prevalece" $
      forAll programStateGen $ \st x y ->
        getData (setData y (setData x st)) === y

    prop "não move o ponteiro de dados" $
      forAll programStateGen $ \st x ->
        dataPointer (setData x st) === dataPointer st

  describe "incrementData" $ do
    prop "soma 1 à célula atual" $
      forAll programStateGen $ \st ->
        getData st < 255 ==> getData (incrementData st) === getData st + 1

    prop "255 vira 0" $
      forAll programStateGen $ \st ->
        getData (incrementData (setData 255 st)) === 0

    prop "não altera a célula seguinte" $
      forAll programStateGen $ \st ->
        getData (jumpForward (incrementData st)) === getData (jumpForward st)

    prop "não altera a célula anterior" $
      forAll programStateGen $ \st ->
        dataPointer st > 0 ==>
          getData (jumpBackward (incrementData st)) === getData (jumpBackward st)

  describe "decrementData" $ do
    prop "subtrai 1 da célula atual" $
      forAll programStateGen $ \st ->
        getData st > 0 ==> getData (decrementData st) === getData st - 1

    prop "0 vira 255" $
      forAll programStateGen $ \st ->
        getData (decrementData (setData 0 st)) === 255

    prop "desfaz incrementData" $
      forAll programStateGen $ \st ->
        decrementData (incrementData st) === st

    prop "é desfeito por incrementData" $
      forAll programStateGen $ \st ->
        incrementData (decrementData st) === st

  describe "jumpForward" $ do
    prop "avança o ponteiro de dados em 1" $
      forAll programStateGen $ \st ->
        dataPointer (jumpForward st) === dataPointer st + 1

    prop "células nunca visitadas valem 0" $
      forAll (choose (1, 100)) $ \n ->
        getData (applyN n jumpForward (initializeProgram (unsafeParse ""))) === 0

    prop "é desfeito por jumpBackward" $
      forAll programStateGen $ \st -> do
        let st' = jumpBackward (jumpForward st)
        dataPointer st' `shouldBe` dataPointer st
        getData st' `shouldBe` getData st

  describe "jumpBackward" $ do
    prop "recua o ponteiro de dados em 1" $
      forAll programStateGen $ \st ->
        dataPointer st > 0 ==> dataPointer (jumpBackward st) === dataPointer st - 1

    it "na célula 0, mantém o ponteiro em 0" $
      dataPointer (jumpBackward (initializeProgram (unsafeParse ""))) `shouldBe` 0

    prop "nunca deixa o ponteiro negativo" $
      forAll programStateGen $ \st ->
        dataPointer (jumpBackward st) >= 0

  describe "incrementIp" $ do
    prop "avança o ponteiro de instrução em 1" $
      forAll programStateGen $ \st ->
        getIp (incrementIp st) === getIp st + 1

  describe "getInstruction" $ do
    it "lê a instrução apontada pelo ip" $ do
      let st = initializeProgram (unsafeParse "+-")
      getInstruction st `shouldBe` Just Increment
      getInstruction (incrementIp st) `shouldBe` Just Decrement

    it "devolve Nothing depois do fim do programa" $
      getInstruction (applyN 2 incrementIp (initializeProgram (unsafeParse "+-")))
        `shouldBe` Nothing

  describe "halt" $ do
    prop "marca o estado como parado" $
      forAll programStateGen $ \st ->
        isHalt (halt st)
