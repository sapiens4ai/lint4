module Poll where

import Effect.Aff (Milliseconds(..), delay)

poll :: Aff Unit
poll = delay (Milliseconds 500.0)
