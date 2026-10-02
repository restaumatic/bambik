module CounterViewModel (blankCounter, freshCount, increment, render) where

import Prelude ((+), show)

blankCounter :: { countLine :: String }
blankCounter = { countLine: "" }

freshCount :: Int
freshCount = 0

increment :: Int -> Int
increment count = count + 1

render :: forall r. Int -> { countLine :: String | r } -> { countLine :: String | r }
render count screen = screen { countLine = show count }
