{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
#ifdef __ghcjs_HOST_OS
{-# LANGUAGE JavaScriptFFI #-}
#endif

module Foreign.JavaScript.Internal.Utils
  ( synchronously
  , freeRequestAnimationFrameCallback
  , js_dataView
  , inAnimationFrameWithoutRoundTrip
  ) where

import Control.Monad (void)
import GHCJS.DOM (inAnimationFrame')
import GHCJS.Concurrent
import GHCJS.DOM.Types (JSM, JSVal, FrameRequestCallback (..))
#if __GLASGOW_HASKELL__ < 900
import GHCJS.Foreign.Callback (releaseCallback)
#else
import GHC.JS.Foreign.Callback (releaseCallback)
#endif

freeRequestAnimationFrameCallback :: FrameRequestCallback -> JSM ()
freeRequestAnimationFrameCallback (FrameRequestCallback cb) = releaseCallback cb

#if __GLASGOW_HASKELL__ < 900
foreign import javascript safe "new DataView($3,$1,$2)"
  js_dataView :: Int -> Int -> JSVal -> IO JSVal
#else
foreign import javascript safe "((start, length, buf) => new DataView(buf, start, length))"
  js_dataView :: Int -> Int -> JSVal -> IO JSVal
#endif

-- | Run the handler in the next animation frame.
inAnimationFrameWithoutRoundTrip :: (Double -> JSM ()) -> JSM ()
inAnimationFrameWithoutRoundTrip = void . inAnimationFrame'
