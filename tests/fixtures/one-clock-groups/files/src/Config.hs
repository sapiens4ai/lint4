module Config where

data Config = Config { timeout :: Int }

limit :: Config -> Int
limit c = timeout c
