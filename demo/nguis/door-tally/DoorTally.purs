module DoorTally (Tally, adultIn, adultOut, childIn, childOut, noAdults, noChildren, passed, tallyLine) where

import Prelude (max, negate, pure, show, ($), (+), (<>))

import Effect.Aff (Aff)

type Tally = { adults :: Int, children :: Int }

noAdults :: Int
noAdults = 0

noChildren :: Int
noChildren = 0

tallyLine :: Tally -> String
tallyLine { adults, children } = show adults <> " adults and " <> show children <> " children inside"

type Passings = [ "Adults passed" :: Int, "Children passed" :: Int ]

adultIn :: Tally -> Aff Passings
adultIn _ = pure $ ."Adults passed" 1

adultOut :: Tally -> Aff Passings
adultOut _ = pure $ ."Adults passed" (-1)

childIn :: Tally -> Aff Passings
childIn _ = pure $ ."Children passed" 1

childOut :: Tally -> Aff Passings
childOut _ = pure $ ."Children passed" (-1)

passed :: Int -> Int -> Int
passed by inside = max 0 (inside + by)
