module ColorMixer (Channel, Mix, Mixer, applyPreset, duskViolet, hexLine, mixedColor, palette, rgb, rgbLine) where

import Prelude (pure, ($), (<>), (<<<), (==), max, min, show)

import Effect.Aff (Aff)

import Data.Int (hexadecimal, round, toStringAs)
import Data.String (length, toUpper)

type Mixer = { "Red" :: Channel, "Green" :: Channel, "Blue" :: Channel }

type Channel =
  { current :: Number
  , min :: Number
  , max :: Number
  , step :: [ discrete :: Number, continuous :: {} ]
  }

type Mix = { "Red" :: Number, "Green" :: Number, "Blue" :: Number }

duskViolet :: Mixer
duskViolet = { "Red": channelRange 96.0, "Green": channelRange 64.0, "Blue": channelRange 160.0 }

hexLine :: Mixer -> String
hexLine channels = hex (mixOf channels)

rgbLine :: Mixer -> String
rgbLine channels = rgb (mixOf channels)

applyPreset
  :: { "Red" :: Channel
     , "Green" :: Channel
     , "Blue" :: Channel
     , preset :: { mix :: Mix, name :: String }
     }
  -> Aff [ "Colour mixed" :: Mixer ]
applyPreset { preset: { mix: m }, "Red": red, "Green": green, "Blue": blue } = pure $ ."Colour mixed" $
  { "Red": red { current = m."Red" }
  , "Green": green { current = m."Green" }
  , "Blue": blue { current = m."Blue" }
  }

palette :: Array { mix :: Mix, name :: String }
palette =
  [ { name: "White", mix: mix 255.0 255.0 255.0 }
  , { name: "Black", mix: mix 0.0 0.0 0.0 }
  , { name: "Crimson", mix: mix 220.0 20.0 60.0 }
  , { name: "Leaf", mix: mix 76.0 175.0 80.0 }
  , { name: "Sky", mix: mix 33.0 150.0 243.0 }
  ]

mix :: Number -> Number -> Number -> Mix
mix red green blue = { "Red": clampChannel red, "Green": clampChannel green, "Blue": clampChannel blue }

mixedColor :: Mixer -> String
mixedColor = rgb <<< mixOf

mixOf :: Mixer -> Mix
mixOf { "Red": red, "Green": green, "Blue": blue } = { "Red": red.current, "Green": green.current, "Blue": blue.current }

hex :: Mix -> String
hex { "Red": red, "Green": green, "Blue": blue } = "#" <> channelHex red <> channelHex green <> channelHex blue

channelHex :: Number -> String
channelHex n =
  let digits = toUpper (toStringAs hexadecimal (round (clampChannel n)))
  in if length digits == 1 then "0" <> digits else digits

rgb :: Mix -> String
rgb { "Red": red, "Green": green, "Blue": blue } = "rgb(" <> channel red <> ", " <> channel green <> ", " <> channel blue <> ")"

channel :: Number -> String
channel = show <<< round <<< clampChannel

clampChannel :: Number -> Number
clampChannel = max minChannel <<< min maxChannel

channelRange :: Number -> Channel
channelRange n = { current: n, min: minChannel, max: maxChannel, step: .discrete 1.0 }

minChannel :: Number
minChannel = 0.0

maxChannel :: Number
maxChannel = 255.0
