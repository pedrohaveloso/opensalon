module Application.Theme where

import Control.Monad (guard)
import qualified Data.Text as Text
import Data.Traversable (traverse)
import Generated.Types
import IHP.Prelude
import Numeric (readHex, showHex)

data Color = Color
  { red :: Double,
    green :: Double,
    blue :: Double
  }
  deriving (Eq, Show)

data ThemePreset = ThemePreset
  { name :: Text,
    primaryColor :: Text,
    accentColor :: Text,
    backgroundColor :: Text
  }
  deriving (Eq, Show)

defaultPreset :: ThemePreset
defaultPreset = ThemePreset {name = "Framboesa", primaryColor = "#a3285a", accentColor = "#f2b04c", backgroundColor = "#fbf6f7"}

themePresets :: [ThemePreset]
themePresets =
  [ defaultPreset,
    ThemePreset {name = "Terracota", primaryColor = "#b04a2f", accentColor = "#8fb3a5", backgroundColor = "#faf7f5"},
    ThemePreset {name = "Alecrim", primaryColor = "#2f6b4f", accentColor = "#e8b7a0", backgroundColor = "#f5f8f6"},
    ThemePreset {name = "Lavanda", primaryColor = "#6a4aa5", accentColor = "#f0c75e", backgroundColor = "#f8f6fb"},
    ThemePreset {name = "Mar", primaryColor = "#1f6683", accentColor = "#f4a582", backgroundColor = "#f4f8fa"},
    ThemePreset {name = "Noite", primaryColor = "#d9a85b", accentColor = "#c9728f", backgroundColor = "#1c1719"}
  ]

applyPreset :: ThemePreset -> SalonSetting -> SalonSetting
applyPreset preset settings =
  settings
    |> set #primaryColor preset.primaryColor
    |> set #accentColor preset.accentColor
    |> set #backgroundColor preset.backgroundColor

isPresetInUse :: SalonSetting -> ThemePreset -> Bool
isPresetInUse settings preset =
  settings.primaryColor
    == preset.primaryColor
    && settings.accentColor
    == preset.accentColor
    && settings.backgroundColor
    == preset.backgroundColor

minimumTextContrast :: Double
minimumTextContrast = 4.5

minimumBackgroundContrast :: Double
minimumBackgroundContrast = 9

black :: Color
black = Color {red = 0, green = 0, blue = 0}

white :: Color
white = Color {red = 1, green = 1, blue = 1}

parseColor :: Text -> Maybe Color
parseColor text = do
  digits <- Text.stripPrefix "#" text
  guard (Text.length digits == 6)
  [red, green, blue] <- traverse parseChannel (Text.chunksOf 2 digits)
  pure Color {red, green, blue}

parseChannel :: Text -> Maybe Double
parseChannel digits = case readHex (cs digits) of
  [(value, "")] -> Just (fromIntegral (value :: Int) / 255)
  _ -> Nothing

formatColor :: Color -> Text
formatColor color = "#" <> Text.concat (map formatChannel [color.red, color.green, color.blue])
  where
    formatChannel channel = Text.justifyRight 2 '0' (cs (showHex (round (channel * 255) :: Int) ""))

mix :: Double -> Color -> Color -> Color
mix amount added base =
  Color
    { red = mixChannel added.red base.red,
      green = mixChannel added.green base.green,
      blue = mixChannel added.blue base.blue
    }
  where
    mixChannel addedChannel baseChannel = addedChannel * amount + baseChannel * (1 - amount)

luminance :: Color -> Double
luminance color = 0.2126 * linear color.red + 0.7152 * linear color.green + 0.0722 * linear color.blue
  where
    linear channel
      | channel <= 0.04045 = channel / 12.92
      | otherwise = ((channel + 0.055) / 1.055) ** 2.4

contrast :: Color -> Color -> Double
contrast first second = (lighter + 0.05) / (darker + 0.05)
  where
    lighter = max (luminance first) (luminance second)
    darker = min (luminance first) (luminance second)

strongestTextOn :: Color -> Color
strongestTextOn background
  | contrast black background >= contrast white background = black
  | otherwise = white

readableOn :: [Color] -> Color -> Color
readableOn backgrounds color =
  [0, 0.05 .. 1]
    |> map (\amount -> roundColor (mix amount strongestText color))
    |> find (\candidate -> all (\background -> contrast candidate background >= minimumTextContrast) backgrounds)
    |> fromMaybe strongestText
  where
    strongestText = maybe black strongestTextOn (head backgrounds)

roundColor :: Color -> Color
roundColor color = fromMaybe color (parseColor (formatColor color))

isValidThemeColor :: Text -> Bool
isValidThemeColor = isJust . parseColor

isUsableBackground :: Text -> Bool
isUsableBackground text = case parseColor text of
  Just color -> contrast (strongestTextOn color) color >= minimumBackgroundContrast
  Nothing -> False

themeVariables :: SalonSetting -> [(Text, Color)]
themeVariables settings =
  [ ("--color-base-100", surface),
    ("--color-base-200", background),
    ("--color-base-300", border),
    ("--color-base-content", text),
    ("--color-primary", primary),
    ("--color-primary-content", readableOn [primary] (strongestTextOn primary)),
    ("--color-secondary", tint),
    ("--color-secondary-content", readableOn [tint] primary),
    ("--color-accent", accent),
    ("--color-accent-content", readableOn [accent] (strongestTextOn accent)),
    ("--color-neutral", text),
    ("--color-neutral-content", readableOn [text] background),
    ("--color-brand", readableOn [background, surface, tint] primary)
  ]
  where
    colorOr fallback color = fromMaybe black (parseColor color <|> parseColor fallback)
    primary = colorOr defaultPreset.primaryColor settings.primaryColor
    accent = colorOr defaultPreset.accentColor settings.accentColor
    background = colorOr defaultPreset.backgroundColor settings.backgroundColor

    surface = roundColor (mix (if isDarkBackground background then 0.06 else 0.75) white background)
    text = roundColor (mix 0.12 primary (strongestTextOn background))
    border = roundColor (mix 0.12 text background)
    tint = roundColor (mix 0.12 primary surface)

themeStyle :: SalonSetting -> Text
themeStyle settings = Text.unwords (colorScheme : map formatVariable (themeVariables settings))
  where
    formatVariable (name, color) = name <> ": " <> formatColor color <> ";"

    colorScheme
      | maybe False isDarkBackground (parseColor settings.backgroundColor) = "color-scheme: dark;"
      | otherwise = "color-scheme: light;"

isDarkBackground :: Color -> Bool
isDarkBackground color = luminance color < 0.2
