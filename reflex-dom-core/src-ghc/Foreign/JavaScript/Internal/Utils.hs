{-# LANGUAGE CPP #-}
{-# LANGUAGE RecursiveDo #-}
module Foreign.JavaScript.Internal.Utils
  ( synchronously
  , freeRequestAnimationFrameCallback
  , js_dataView
  , inAnimationFrameWithoutRoundTrip
  ) where

#ifdef ghcjs_HOST_OS
import Control.Monad (void)
import GHCJS.DOM (inAnimationFrame')
#else
import Control.Concurrent.MVar (putMVar, takeMVar)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import GHCJS.DOM (currentWindowUnchecked)
import GHCJS.DOM.AnimationFrameProvider (requestAnimationFrame_)
import GHCJS.DOM.FrameRequestCallback (newFrameRequestCallbackSync)
import GHCJS.DOM.Types (askJSM)
import Language.Javascript.JSaddle.Types (JSContextRef (..))
#endif
import GHCJS.DOM.Types (Callback (..), JSM, JSVal, FrameRequestCallback (..))
import Language.Javascript.JSaddle.Object (freeFunction, jsg, new)

synchronously :: JSM a -> JSM a
synchronously = id

freeRequestAnimationFrameCallback :: FrameRequestCallback -> JSM ()
freeRequestAnimationFrameCallback (FrameRequestCallback (Callback cb)) = freeFunction cb

js_dataView :: Int -> Int -> JSVal -> JSM JSVal
js_dataView off len ref = new (jsg "DataView") (ref, off, len)

-- | 'inAnimationFrame'' without waiting for the page. Handlers that are added
-- before the next frame run in a single callback, in the order they were
-- added.
inAnimationFrameWithoutRoundTrip :: (Double -> JSM ()) -> JSM ()
#ifdef ghcjs_HOST_OS
-- On the JavaScript backend JSM is IO, so there is no page to wait for and no
-- JSContextRef that holds the handlers.
inAnimationFrameWithoutRoundTrip = void . inAnimationFrame'
#else
-- inAnimationFrame' reads the frame id that requestAnimationFrame returns,
-- which never arrives once the page is gone.
inAnimationFrameWithoutRoundTrip handler = do
  handlersVar <- animationFrameHandlers <$> askJSM
  pendingHandlers <- liftIO $ takeMVar handlersVar
  liftIO $ putMVar handlersVar (handler : pendingHandlers)
  when (null pendingHandlers) $ do
    window <- currentWindowUnchecked
    rec callback@(FrameRequestCallback (Callback callbackFunction)) <-
          newFrameRequestCallbackSync $ \timestamp -> do
            freeFunction callbackFunction
            handlersToRun <- liftIO $ takeMVar handlersVar
            liftIO $ putMVar handlersVar []
            forM_ (reverse handlersToRun) ($ timestamp)
    requestAnimationFrame_ window callback
#endif
