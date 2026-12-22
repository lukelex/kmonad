module KMonad.Keyboard.IO.Pointer (nativePointer) where

import Foreign.C.Types
import KMonad.Keyboard.Types
import KMonad.Prelude
import KMonad.Util
import qualified KMonad.Model.Pointer as P

foreign import ccall "km_pointer_open" open :: IO CInt
foreign import ccall "km_pointer_close" close :: CInt -> IO ()
foreign import ccall "km_pointer_send" send :: CInt -> CInt -> CInt -> CInt -> IO CInt

nativePointer :: Acquire (P.Event -> IO ())
nativePointer = write <$> mkAcquire acquire close
  where
    acquire = do
      fd <- open
      when (fd < 0) $ throwString "Could not open virtual mouse"
      pure fd
    write fd e = do
      let (kind,x,y) = case e of
            P.Motion a b -> (0,a,b)
            P.Wheel a b -> (1,a,b)
            P.ButtonEvent b sw -> (2,fromEnum b,if sw == Press then 1 else 0)
      result <- send fd kind (fromIntegral x) (fromIntegral y)
      when (result < 0) $ throwString ("Could not send pointer event: " <> show e)
