module FFI.TextEncoder
  ( encodeUtf8
  , decodeUtf8
  , byteLength
  ) where

import Data.ArrayBuffer.Types (Uint8Array)

foreign import encodeUtf8 :: String -> Uint8Array

foreign import decodeUtf8 :: Uint8Array -> String

-- | The number of bytes of a text in UTF-8.
foreign import byteLength :: String -> Int
