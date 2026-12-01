module Worker where

import Clock (tick)

run :: IO ()
run = tick 1000

runTwice :: IO ()
runTwice = run >> run
