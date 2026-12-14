module Weather (Bulletin, BulletinRow, CityChoice, ForecastRequest, Report, Requested, Station, asForecast, cityLine, conditionLine, fetchReport, forecastRequests, heatLine, humidityWindLine, isCurrent, maintenanceLine, offlineLine, servedLine, temperatureLine, warningLine, warsawBulletin) where

import Prelude (discard, mod, otherwise, pure, show, (*), (+), (-), (<#>), (<>), (==), (>=))

import Data.Array (elem, find)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number.Format (fixed, toStringWith)
import Data.Variant (match)
import Effect.Aff (Aff, Milliseconds(..), delay)

type Bulletin = { | BulletinRow () }

type Requested = { | BulletinRow ( requested :: CityChoice ) }

type BulletinRow r = ( report :: Report, servedReports :: Int | r )

type Report =
  { city :: String
  , condition :: String
  , humidity :: Int
  , temperature :: Number
  , wind :: Number
  }

type ForecastRequest = { city :: String, sample :: Int }

type Station = { city :: String }

type CityChoice = { focus :: [ current :: {}, other :: {} ], request :: ForecastRequest }

warsawBulletin :: Bulletin
warsawBulletin = { report: conditionsFor "Warsaw" 0, servedReports: 1 }

temperatureLine :: Bulletin -> String
temperatureLine { report } = toStringWith (fixed 0) report.temperature <> " °C"

conditionLine :: Bulletin -> String
conditionLine { report } = report.condition <> " in " <> report.city

humidityWindLine :: Bulletin -> String
humidityWindLine { report } = "Humidity " <> show report.humidity <> "% · Wind " <> toStringWith (fixed 0) report.wind <> " km/h"

servedLine :: Bulletin -> String
servedLine { servedReports } = "Simulated service · " <> if servedReports == 1 then "1 report served" else show servedReports <> " reports served"

serviceDelay :: { ms :: Number }
serviceDelay = { ms: 800.0 }

climateTable :: Array Report
climateTable =
  [ { city: "Warsaw", temperature: 21.0, condition: "Partly cloudy", humidity: 55, wind: 12.0 }
  , { city: "Lisbon", temperature: 27.0, condition: "Sunny", humidity: 48, wind: 18.0 }
  , { city: "Reykjavik", temperature: 11.0, condition: "Drizzle", humidity: 82, wind: 26.0 }
  , { city: "Cairo", temperature: 36.0, condition: "Clear sky", humidity: 22, wind: 9.0 }
  , { city: "Singapore", temperature: 31.0, condition: stormCondition, humidity: 88, wind: 7.0 }
  , { city: "Sydney", temperature: 17.0, condition: "Showers", humidity: 64, wind: 21.0 }
  , { city: "Nuuk", temperature: 2.0, condition: "Snow", humidity: 78, wind: 30.0 }
  , { city: "Ushuaia", temperature: 6.0, condition: "Overcast", humidity: 70, wind: 24.0 }
  ]

offlineStations :: Array String
offlineStations = [ "Nuuk" ]

maintainedStations :: Array String
maintainedStations = [ "Ushuaia" ]

conditionsFor :: String -> Int -> Report
conditionsFor city sample =
  let base = firstWithCity city
  in base
    { temperature = base.temperature + toNumber (sample * 3 `mod` 5) - 2.0
    , humidity = base.humidity + (sample * 7 `mod` 9) - 4
    , wind = base.wind + toNumber (sample * 5 `mod` 7) - 3.0
    }

firstWithCity :: String -> Report
firstWithCity city = fromMaybe unknownTerritory (find (\r -> r.city == city) climateTable)

unknownTerritory :: Report
unknownTerritory = { city: "Unknown", temperature: 0.0, condition: "No data", humidity: 0, wind: 0.0 }

fetchReport
  :: Requested
  -> Aff
       [ "Forecast fetched" :: Bulletin
       , "Heat warning" :: Bulletin
       , "Station offline" :: Station
       , "Station under maintenance" :: Station
       , "Weather warning" :: Bulletin
       ]
fetchReport { requested: { request: { city, sample } }, servedReports } = do
  delay (Milliseconds serviceDelay.ms)
  pure (outcome (conditionsFor city sample))
  where
  outcome report
    | city `elem` offlineStations = ."Station offline" { city }
    | city `elem` maintainedStations = ."Station under maintenance" { city }
    | report.condition == stormCondition = ."Weather warning" (served report)
    | report.temperature >= heatThreshold = ."Heat warning" (served report)
    | otherwise = ."Forecast fetched" (served report)
  served report = { report, servedReports: servedReports + 1 }

stormCondition :: String
stormCondition = "Thunderstorm"

heatThreshold :: Number
heatThreshold = 34.0

warningLine :: Bulletin -> String
warningLine { report: { city, condition } } = condition <> " over " <> city <> ". Stay indoors if you can; the forecast follows."

heatLine :: Bulletin -> String
heatLine { report: { city, temperature } } = toStringWith (fixed 0) temperature <> " °C in " <> city <> ". Drink water and keep to the shade; the forecast follows."

offlineLine :: Station -> String
offlineLine { city } = "The station in " <> city <> " is not reporting. Pick another city."

maintenanceLine :: Station -> String
maintenanceLine { city } = "The station in " <> city <> " is under maintenance. Its readings return tomorrow."

asForecast :: [ "Heat warning" :: Bulletin, "Weather warning" :: Bulletin ] -> [ "Forecast fetched" :: Bulletin ]
asForecast = match { "Heat warning": ."Forecast fetched", "Weather warning": ."Forecast fetched" }


forecastRequests :: Bulletin -> Array CityChoice
forecastRequests { servedReports, report } = climateTable <#> \r ->
  { request: { city: r.city, sample: servedReports }, focus: if r.city == report.city then .current {} else .other {} }

isCurrent :: CityChoice -> Boolean
isCurrent { focus } = match { current: \_ -> true, other: \_ -> false } focus

cityLine :: CityChoice -> String
cityLine { request } = request.city
