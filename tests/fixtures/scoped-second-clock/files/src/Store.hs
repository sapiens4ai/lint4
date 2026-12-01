module Store where

import Control.Concurrent (threadDelay)

replace :: Int -> IO ()
replace attempt = rename attempt

retry :: Int -> IO ()
retry attempt = threadDelay 10000 >> replace (attempt + 1)
