{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module Test.Util.ChromeFlags where

import Control.Exception (bracket)
import Data.Text
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Temp

-- | Chrome (and ChromeDriver, which spawns it as a child) place the
-- @org.chromium.Chromium.\<X\>\/SingletonSocket@ under @$TMPDIR@, not under
-- @--user-data-dir@.  In @nix-shell@, @$TMPDIR@ is a 70+-character path of the
-- form @\/tmp\/nix-shell-\<hash\>\/build-top-\<hash\>@; appending Chrome's
-- singleton subdirectory then exceeds Linux's 108-character @AF_UNIX@
-- sun_path limit and Chrome aborts at startup with @Chrome instance exited@.
--
-- To avoid this we:
--
--   * Override @$TMPDIR@ to @\/tmp@ for the duration of the action so any
--     chromedriver\/chromium subprocess inherits a short temp path.
--   * Place the @--user-data-dir@ directly under @\/tmp@ for the same reason.
--   * Add @--disable-dev-shm-usage@ to defend against small @\/dev\/shm@.
withSandboxedChromeFlags :: Bool -> ([Text] -> IO a) -> IO a
withSandboxedChromeFlags headless action =
  bracket
    (lookupEnv "TMPDIR")
    (\case
      Nothing  -> unsetEnv "TMPDIR"
      Just old -> setEnv "TMPDIR" old)
    (\_ -> do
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
