module Lookup where

import System.Timeout (timeout)

find :: Name -> IO (Maybe Device)
find name = timeout nativeLookupTimeoutMicros (lookupDevice name)
