module Application.Helper.Format where

import Data.Char (isDigit)
import qualified Data.Text as Text
import IHP.Prelude
import Text.Read (readMaybe)

formatPrice :: Int -> Text
formatPrice priceInCents = sign <> "R$ " <> groupThousands (tshow reais) <> "," <> Text.justifyRight 2 '0' (tshow cents)
  where
    (reais, cents) = abs priceInCents `divMod` 100
    sign = if priceInCents < 0 then "-" else ""

groupThousands :: Text -> Text
groupThousands digits =
  digits
    |> Text.reverse
    |> Text.chunksOf 3
    |> Text.intercalate "."
    |> Text.reverse

formatPriceInput :: Int -> Text
formatPriceInput priceInCents = Text.drop 3 (formatPrice priceInCents)

parsePrice :: Text -> Maybe Int
parsePrice input =
  case Text.splitOn "," amount of
    [reais] | isNumber reais -> Just (toCents reais "00")
    [reais, cents] | isNumber reais && isNumber cents && Text.length cents <= 2 -> Just (toCents reais (Text.justifyLeft 2 '0' cents))
    _ -> Nothing
  where
    amount = input |> Text.replace "R$" "" |> Text.replace "." "" |> Text.strip
    isNumber digits = not (Text.null digits) && Text.length digits <= 6 && Text.all isDigit digits
    toCents reais cents = fromMaybe 0 (readMaybe (cs (reais <> cents)))

formatDuration :: Int -> Text
formatDuration durationInMinutes
  | hours == 0 = tshow minutes <> " min"
  | minutes == 0 = tshow hours <> "h"
  | otherwise = tshow hours <> "h" <> Text.justifyRight 2 '0' (tshow minutes)
  where
    (hours, minutes) = durationInMinutes `divMod` 60

formatTimeOfDay :: TimeOfDay -> Text
formatTimeOfDay = cs . formatTime defaultTimeLocale "%H:%M"

formatHour :: LocalTime -> Text
formatHour moment = formatTimeOfDay moment.localTimeOfDay

formatDate :: Day -> Text
formatDate = cs . formatTime defaultTimeLocale "%d/%m/%Y"

formatShortDate :: Day -> Text
formatShortDate = cs . formatTime defaultTimeLocale "%d/%m"

formatLongDate :: Day -> Text
formatLongDate day = weekdayName (dayOfWeek day) <> ", " <> dayNumber <> " de " <> monthName
  where
    dayNumber = cs (formatTime defaultTimeLocale "%-d" day)
    monthNumber = cs (formatTime defaultTimeLocale "%-m" day) |> readMaybe |> fromMaybe 1
    monthName = monthNames !! (monthNumber - 1)

formatDateTime :: LocalTime -> Text
formatDateTime moment = formatLongDate moment.localDay <> ", às " <> formatHour moment

monthNames :: [Text]
monthNames =
  [ "janeiro",
    "fevereiro",
    "março",
    "abril",
    "maio",
    "junho",
    "julho",
    "agosto",
    "setembro",
    "outubro",
    "novembro",
    "dezembro"
  ]

weekdayName :: DayOfWeek -> Text
weekdayName = \case
  Monday -> "segunda-feira"
  Tuesday -> "terça-feira"
  Wednesday -> "quarta-feira"
  Thursday -> "quinta-feira"
  Friday -> "sexta-feira"
  Saturday -> "sábado"
  Sunday -> "domingo"

shortWeekdayName :: DayOfWeek -> Text
shortWeekdayName = Text.take 3 . weekdayName

capitalize :: Text -> Text
capitalize text = Text.toUpper (Text.take 1 text) <> Text.drop 1 text

onlyDigits :: Text -> Text
onlyDigits = Text.filter isDigit

formatPhone :: Text -> Text
formatPhone phone
  | Text.length phone `elem` [10, 11] = "(" <> areaCode <> ") " <> prefix <> "-" <> suffix
  | otherwise = phone
  where
    (areaCode, number) = Text.splitAt 2 phone
    (prefix, suffix) = Text.splitAt (Text.length number - 4) number

parseDate :: Text -> Maybe Day
parseDate = parseTimeM True defaultTimeLocale "%Y-%m-%d" . cs

parseTimeOfDay :: Text -> Maybe TimeOfDay
parseTimeOfDay = parseTimeM True defaultTimeLocale "%H:%M" . cs . Text.take 5

parseDateTime :: Text -> Maybe LocalTime
parseDateTime = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M" . cs . Text.take 16

inputDateTime :: LocalTime -> Text
inputDateTime = cs . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M"
