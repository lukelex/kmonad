module KMonad.Keyboard.IO.Mac.IOKitSource
  ( iokitSource
  , iokitRegistryIDSource
  , iokitSerialSource
  )
where

import KMonad.Prelude

import Foreign.Marshal hiding (void)
import Foreign.Ptr
import Foreign.Storable
import Foreign.C.String
import Foreign.C.Types (CInt(..))
import qualified Control.Exception as E
import qualified RIO.ByteString as B
import System.IO.Error (userError)

import KMonad.Keyboard
import KMonad.Keyboard.IO
import KMonad.Keyboard.IO.Mac.Types

--------------------------------------------------------------------------------

-- | Use the mac c-api to `grab` a keyboard
foreign import ccall "grab_kb"
  grab_kb :: CString -> Word64 -> Word16 -> Word16 -> CString -> IO CInt

-- | Release the keyboard hook
foreign import ccall "release_kb"
  release_kb :: IO CInt

-- | Pass a pointer to a buffer to wait_key, when it returns the buffer can be
-- read for the next key event.
foreign import ccall "wait_key"
  wait_key :: Ptr MacKeyEvent -> IO CInt


newtype EvBuf = EvBuf
  { _buffer :: Ptr MacKeyEvent
  }
makeLenses ''EvBuf

-- | Return a KeySource using the Mac IOKit approach
iokitSource :: HasLogFunc e
  => Maybe String
  -> RIO e (Acquire KeySource)
iokitSource name = iokitSourceWith $ case name of
  Nothing -> grab_kb nullPtr 0 0 0 nullPtr
  Just s -> withCString s $ \p -> grab_kb p 0 0 0 nullPtr

-- | Return a KeySource that seizes exactly the keyboard with this IOKit
-- registry entry ID. Unlike 'iokitSource', this never matches a second
-- keyboard with the same product name.
iokitRegistryIDSource :: HasLogFunc e
  => Word64
  -> RIO e (Acquire KeySource)
iokitRegistryIDSource 0 = throwIO $ userError "Invalid IOKit registry ID"
iokitRegistryIDSource registryID = iokitSourceWith $ grab_kb nullPtr registryID 0 0 nullPtr

iokitSerialSource :: HasLogFunc e => Word16 -> Word16 -> Text -> RIO e (Acquire KeySource)
iokitSerialSource vendor productID serial = iokitSourceWith $
  B.useAsCString (encodeUtf8 serial) (grab_kb nullPtr 0 vendor productID)

iokitSourceWith :: HasLogFunc e
  => IO CInt
  -> RIO e (Acquire KeySource)
iokitSourceWith open = mkKeySource (iokitOpen open) iokitClose iokitRead


--------------------------------------------------------------------------------

-- | Ask IOKit to open keyboards matching the specified name
iokitOpen :: HasLogFunc e
  => IO CInt
  -> RIO e EvBuf
iokitOpen open = do
  logInfo "Opening IOKit devices"
  liftIO $ E.bracketOnError (malloc @MacKeyEvent) free $ \buf -> do
    result <- open
    unless (result == 0) $ throwIO $ userError "IOKit keyboard acquisition failed"
    pure $ EvBuf buf

-- | Ask Mac to close the queue
iokitClose :: HasLogFunc e => EvBuf -> RIO e ()
iokitClose b = do
  logInfo "Closing IOKit devices"
  liftIO $ do
    result <- release_kb
    free $ b^.buffer
    unless (result == 0) $ throwIO $ userError "IOKit keyboard release failed"

-- | Get a new 'KeyEvent' from Mac
--
-- NOTE: This can throw an error if the event fails to convert.
iokitRead :: HasLogFunc e => EvBuf -> RIO e KeyEvent
iokitRead b = do
  we <- liftIO $ next (b^.buffer)
  case fromMacKeyEvent we of
    Nothing -> iokitRead b
    Just e  -> either throwIO pure e
 where
  -- Return periodically to the RTS so cancellation can unwind the source.
  next p = wait_key p >>= \case
    1 -> peek p
    0 -> next p
    _ -> throwIO $ userError "IOKit keyboard disconnected or input stopped"
