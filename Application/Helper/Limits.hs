module Application.Helper.Limits where

import IHP.Prelude

maximumNameLength :: Int
maximumNameLength = 120

maximumEmailLength :: Int
maximumEmailLength = 254

minimumPasswordLength :: Int
minimumPasswordLength = 8

maximumPasswordLength :: Int
maximumPasswordLength = 128

maximumSalonNameLength :: Int
maximumSalonNameLength = 80

maximumHeadlineLength :: Int
maximumHeadlineLength = 120

maximumSiteDescriptionLength :: Int
maximumSiteDescriptionLength = 300

maximumAddressLength :: Int
maximumAddressLength = 200

maximumSlideDescriptionLength :: Int
maximumSlideDescriptionLength = 200

maximumServiceDescriptionLength :: Int
maximumServiceDescriptionLength = 2000

maximumReasonLength :: Int
maximumReasonLength = 200

maximumNotesLength :: Int
maximumNotesLength = 500

maximumDurationInMinutes :: Int
maximumDurationInMinutes = 720

maximumQuantity :: Int
maximumQuantity = 9999

maximumDeadlineInDays :: Int
maximumDeadlineInDays = 60
