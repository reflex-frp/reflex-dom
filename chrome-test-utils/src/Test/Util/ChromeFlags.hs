{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module Test.Util.ChromeFlags where

import Control.Exception (bracket)
import Data.Text
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Temp

-- | Run an action with flags for a Chrome that uses a temporary profile.
-- @TMPDIR@ is set to @\/tmp@ while the action runs.
withSandboxedChromeFlags :: Bool -> ([Text] -> IO a) -> IO a
withSandboxedChromeFlags headless action =
  bracket
    (lookupEnv "TMPDIR")
    (\case
      Nothing  -> unsetEnv "TMPDIR"
      Just old -> setEnv "TMPDIR" old)
    (\_ -> do
      -- Chrome puts a Unix socket in $TMPDIR, and nix-shell's TMPDIR makes the
      -- socket's path exceed the 108-character limit.
      setEnv "TMPDIR" "/tmp"
      withTempDirectory "/tmp" "rdt" $ \tmp ->
        action
          [ if headless then "--headless" else "--auto-open-devtools-for-tabs"
          , "--disable-gpu"
          , "--disable-dev-shm-usage"
          , "--no-sandbox"
          , "--remote-debugging-port=9222"
          , "--user-data-dir=" <> pack tmp
          ])
