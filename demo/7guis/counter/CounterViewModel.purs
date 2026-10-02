module CounterViewModel (countLine, freshCount, increment) where

import Prelude ((+), show)

freshCount :: { count :: Int }
freshCount = { count: 0 }

increment :: forall r. { count :: Int | r } -> { count :: Int | r }
increment c = c { count = c.count + 1 }

countLine :: forall r. { count :: Int | r } -> String
countLine { count } = show count
