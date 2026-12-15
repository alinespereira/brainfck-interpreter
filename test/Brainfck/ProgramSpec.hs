module Brainfck.ProgramSpec (spec) where

import Data.Either (isLeft, isRight)

import Generators
import SpecHelper

import Brainfck.Program

spec :: Spec
spec = describe "Brainfck.Program" $ do
  describe "parseProgram" $ do
    context "com instruções válidas e colchetes balanceados" $ do
      prop "aceita o programa" $
        forAll balancedProgramGen $ \src ->
          parseProgram src `shouldSatisfy` isRight

      it "aceita o programa vazio" $
        parseProgram "" `shouldSatisfy` isRight

      it "aceita laços aninhados" $
        parseProgram "+[-[>+<]>[<+>-]]." `shouldSatisfy` isRight

    context "com caracteres que não são instruções (comentários)" $ do
      prop "trata um programa só de comentários como vazio" $
        forAll commentGen $ \src ->
          parseProgram src === parseProgram ""

      prop "ignora os comentários e mantém as instruções" $
        forAll balancedProgramGen $ \src ->
          forAll (withComments src) $ \commented ->
            parseProgram commented === parseProgram src

      it "ignora um caractere no meio das instruções" $
        parseProgram "+x-" `shouldBe` parseProgram "+-"

      it "ignora espaços, quebras de linha e texto" $
        parseProgram "+ soma um\n[ laço ] fim" `shouldBe` parseProgram "+[]"

      prop "continua rejeitando colchetes desbalanceados" $
        forAll unbalancedProgramGen $ \src ->
          forAll (withComments src) $ \commented ->
            parseProgram commented `shouldSatisfy` isLeft

    context "com colchetes desbalanceados" $ do
      prop "rejeita o programa" $
        forAll unbalancedProgramGen $ \src ->
          parseProgram src `shouldSatisfy` isLeft

      it "rejeita '[' sem fechamento" $
        parseProgram "[[]" `shouldSatisfy` isLeft

      it "rejeita ']' sem abertura" $
        parseProgram "[]]" `shouldSatisfy` isLeft

      it "rejeita ']' antes do '[' correspondente" $
        parseProgram "][" `shouldSatisfy` isLeft
