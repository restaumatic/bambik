module Counter (Count, countLine, freshCount, increment) where

import Prelude (pure, ($), (+), show)

import Effect.Aff (Aff)

type Count = { counted :: Int }

freshCount :: Count
freshCount = { counted: 0 }

countLine :: Count -> String
countLine { counted } = show counted

increment :: Count -> Aff [ "Counted" :: Count ]
increment m = pure $ ."Counted" $ m { counted = m.counted + 1 }
