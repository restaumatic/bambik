module FocusForm (blankName, greetLine) where

import Prelude ((<>))

blankName :: {} -> String
blankName _ = ""

greetLine :: { "Name" :: String } -> String
greetLine r = "Hello, " <> r."Name"
