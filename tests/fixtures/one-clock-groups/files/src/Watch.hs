module Watch where

import GHC.Conc (registerDelay)

watch :: Int -> IO (TVar Bool)
watch micros = registerDelay micros
