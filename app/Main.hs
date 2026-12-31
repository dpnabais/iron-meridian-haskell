{-# LANGUAGE CPP #-}

-- | Iron Meridian: fly the assault, fight the ground war, take back the island.
module Main (main) where

import Iron.Plat.Headless
import Iron.Run
import System.Environment
#if defined(darwin_HOST_OS)
import Iron.Plat.Mac (openWindow)
#elif defined(mingw32_HOST_OS)
import Iron.Plat.Windows (openWindow)
#else
import Iron.Plat.Linux (openWindow)
#endif

main :: IO ()
main = do
  headless <- lookupEnv "IRON_HEADLESS"
  run =<< maybe openWindow (const openHeadless) headless
