module KMonad.Keyboard.IO.Windows.LowLevelHookSource (llHook) where

import KMonad.Prelude
import Foreign.Marshal (alloca)
import Foreign.Ptr
import Foreign.Storable
import KMonad.Keyboard
import KMonad.Keyboard.IO
import KMonad.Keyboard.IO.Windows.Types

foreign import ccall "grab_kb" grab_kb :: IO Word32
foreign import ccall "release_kb" release_kb :: IO ()
foreign import ccall "wait_key" wait_key :: Ptr WinKeyEvent -> IO Word32

llHook :: HasLogFunc e => RIO e (Acquire KeySource)
llHook = mkKeySource open (const $ liftIO release_kb) (const readEvent)
 where
  open = do
    logInfo "Registering low-level Windows keyboard hook"
    result <- liftIO grab_kb
    unless (result == 0) $ throwIO $ WinHookError result

readEvent :: RIO e KeyEvent
readEvent = do
  event <- liftIO $ alloca next
  either throwIO pure $ fromWinKeyEvent event
 where
  -- Periodically return to the RTS for cancellation even on an idle desktop.
  next p = wait_key p >>= \case
    0 -> peek p
    1460 -> next p -- ERROR_TIMEOUT
    err -> throwIO $ WinHookError err
