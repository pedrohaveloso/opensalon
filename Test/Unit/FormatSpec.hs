module Test.Unit.FormatSpec where

import Application.Helper.Format
import IHP.Prelude
import Test.Hspec
import Test.QuickCheck (property, (==>))

tests :: Spec
tests = do
  describe "formatPrice" do
    it "usa o formato brasileiro" do
      formatPrice 4500 `shouldBe` "R$ 45,00"
      formatPrice 123456705 `shouldBe` "R$ 1.234.567,05"
      formatPrice 0 `shouldBe` "R$ 0,00"
      formatPrice (-150) `shouldBe` "-R$ 1,50"

  describe "parsePrice" do
    it "lê preços digitados de várias formas" do
      parsePrice "45" `shouldBe` Just 4500
      parsePrice "45,9" `shouldBe` Just 4590
      parsePrice "R$ 1.250,00" `shouldBe` Just 125000

    it "recusa o que não é preço" do
      parsePrice "" `shouldBe` Nothing
      parsePrice "-10" `shouldBe` Nothing
      parsePrice "10,999" `shouldBe` Nothing
      parsePrice "dez reais" `shouldBe` Nothing
      parsePrice "99999999999999" `shouldBe` Nothing

    it "reconhece os preços já formatados" do
      property \cents -> cents >= 0 && cents < 99999999 ==> parsePrice (formatPriceInput cents) == Just cents

  describe "formatDuration" do
    it "mostra horas e minutos" do
      formatDuration 45 `shouldBe` "45 min"
      formatDuration 120 `shouldBe` "2h"
      formatDuration 65 `shouldBe` "1h05"

  describe "formatLongDate" do
    it "escreve o dia da semana e o mês em português" do
      formatLongDate (fromGregorian 2026 12 23) `shouldBe` "quarta-feira, 23 de dezembro"
      formatLongDate (fromGregorian 2027 3 6) `shouldBe` "sábado, 6 de março"

  describe "formatPhone" do
    it "formata celulares e telefones fixos" do
      formatPhone "14991234567" `shouldBe` "(14) 99123-4567"
      formatPhone "1434567890" `shouldBe` "(14) 3456-7890"

    it "não altera formatos desconhecidos" do
      formatPhone "123" `shouldBe` "123"

  describe "campos de data e hora" do
    it "lê valores válidos" do
      parseDate "2026-12-23" `shouldBe` Just (fromGregorian 2026 12 23)
      parseTimeOfDay "09:40" `shouldBe` Just (TimeOfDay 9 40 0)

    it "recusa valores impossíveis" do
      parseDate "2026-02-30" `shouldBe` Nothing
      parseTimeOfDay "25:00" `shouldBe` Nothing
      parseDateTime "2026-12-23" `shouldBe` Nothing
