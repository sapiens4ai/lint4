module Clock where

import Control.Concurrent (threadDelay)

tick :: Int -> IO ()
tick micros = threadDelay micros
