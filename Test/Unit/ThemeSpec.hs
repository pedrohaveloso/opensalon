module Test.Unit.ThemeSpec where

import Application.Theme
import Generated.Types
import IHP.ModelSupport
import IHP.Prelude
import Test.Hspec
import Test.QuickCheck

newtype AnyColor = AnyColor Color deriving (Show)

instance Arbitrary AnyColor where
  arbitrary = AnyColor <$> (Color <$> channel <*> channel <*> channel)
    where
      channel = (/ 255) . fromIntegral <$> choose (0 :: Int, 255)

settingsWith :: Color -> Color -> Color -> SalonSetting
settingsWith primary accent background =
  newRecord @SalonSetting
    |> set #primaryColor (formatColor primary)
    |> set #accentColor (formatColor accent)
    |> set #backgroundColor (formatColor background)

contrastBetween :: SalonSetting -> Text -> Text -> Double
contrastBetween settings textVariable backgroundVariable =
  contrast (colorOf textVariable) (colorOf backgroundVariable)
  where
    colorOf name = fromMaybe black (lookup name (themeVariables settings))

readablePairs :: [(Text, Text)]
readablePairs =
  [ ("--color-base-content", "--color-base-100"),
    ("--color-base-content", "--color-base-200"),
    ("--color-base-content", "--color-base-300"),
    ("--color-primary-content", "--color-primary"),
    ("--color-secondary-content", "--color-secondary"),
    ("--color-accent-content", "--color-accent"),
    ("--color-neutral-content", "--color-neutral"),
    ("--color-brand", "--color-base-100"),
    ("--color-brand", "--color-base-200"),
    ("--color-brand", "--color-secondary")
  ]

unreadablePairs :: SalonSetting -> [(Text, Text)]
unreadablePairs settings =
  filter (\(text, background) -> contrastBetween settings text background < minimumTextContrast) readablePairs

tests :: Spec
tests = do
  describe "parseColor" do
    it "lê cores hexadecimais" do
      parseColor "#ff0000" `shouldBe` Just Color {red = 1, green = 0, blue = 0}

    it "recusa valores que não são cores" do
      map parseColor ["", "ff0000", "#fff", "#gggggg", "#ff0000;", "red"] `shouldBe` replicate 6 Nothing

    it "reconhece as cores já formatadas" do
      property \(AnyColor color) -> fmap formatColor (parseColor (formatColor color)) == Just (formatColor color)

  describe "contrast" do
    it "vai de 1 a 21" do
      contrast white white `shouldBe` 1
      round (contrast white black) `shouldBe` (21 :: Int)

  describe "themeVariables" do
    it "mantém o texto legível em todos os temas prontos" do
      forM_ themePresets \preset ->
        unreadablePairs (applyPreset preset newRecord) `shouldBe` []

    it "mantém o texto legível com qualquer cor aceita" do
      property \(AnyColor primary) (AnyColor accent) (AnyColor background) ->
        isUsableBackground (formatColor background)
          ==> unreadablePairs (settingsWith primary accent background)
          === []

  describe "isUsableBackground" do
    it "recusa fundos de tom médio" do
      map isUsableBackground ["#ffffff", "#1c1719", "#808080", "azul"] `shouldBe` [True, True, False, False]

    it "aceita o fundo de todos os temas prontos" do
      all (isUsableBackground . (.backgroundColor)) themePresets `shouldBe` True
