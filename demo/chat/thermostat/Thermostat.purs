module Thermostat (Heating, heatingLine, mildEvening, turnDown, turnUp) where

import Prelude (pure, show, ($), (+), (-), (<>))

import Effect.Aff (Aff)

-- | What the thermostat holds: the temperature it heats the house to, in °C.
type Heating = { target :: Int }

-- | The setting the evening starts at.
mildEvening :: Heating
mildEvening = { target: 20 }

-- | The setting, as a sentence.
heatingLine :: Heating -> String
heatingLine { target } = "The heating is set to " <> show target <> "°C."

-- | One degree warmer.
turnUp :: Heating -> Aff [ "Heating changed" :: Heating ]
turnUp heating = pure $ ."Heating changed" $ heating { target = heating.target + 1 }

-- | One degree cooler.
turnDown :: Heating -> Aff [ "Heating changed" :: Heating ]
turnDown heating = pure $ ."Heating changed" $ heating { target = heating.target - 1 }
