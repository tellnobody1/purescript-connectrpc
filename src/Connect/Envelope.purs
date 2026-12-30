module Connect.Envelope (frame, consume) where

import Prelude
import Connect.Http (Response)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Promise (Promise, toAffE)
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe)
import Data.TextDecoder (decodeUtf8)
import Effect (Effect)
import Effect.Aff (Aff, bracket, error, throwError, try)
import Effect.Class (liftEffect)
import Proto.Uint8Array (Uint8Array)
import Proto.Uint8Array as Bytes

foreign import data Reader :: Type
foreign import getReader :: Response -> Effect Reader
foreign import read :: Reader -> Effect (Promise { done :: Boolean, value :: Nullable Uint8Array })
foreign import cancel :: Reader -> Effect (Promise Unit)
foreign import release :: Reader -> Effect Unit
foreign import allocate :: Int -> Effect Uint8Array
foreign import copy :: Uint8Array -> Int -> Uint8Array -> Effect Unit

frame :: Uint8Array -> Uint8Array
frame bytes =
  let n = Bytes.length bytes
      byte divisor = (n / divisor) `mod` 256
  in Bytes.concatAll [ Bytes.fromArray [ 0, byte 16777216, byte 65536, byte 256, byte 1 ], bytes ]

-- Fetch chunks can split headers and messages or contain many complete envelopes.
type Cursor = { bytes :: Uint8Array, offset :: Int }

next :: Reader -> Aff (Maybe Cursor)
next reader = tailRecM step unit
  where
  step _ = do
    { done, value } <- toAffE (read reader)
    if done then pure (Done Nothing)
    else case toMaybe value of
      Just bytes | Bytes.length bytes == 0 -> pure (Loop unit)
      Just bytes -> pure (Done (Just { bytes, offset: 0 }))
      Nothing -> throwError (error "Missing response bytes")

-- Only fragmented reads allocate a mutable staging buffer. Publish it once, when full.
takeBytes :: Reader -> Int -> Cursor -> Aff { bytes :: Uint8Array, rest :: Cursor }
takeBytes reader size cursor
  | size <= Bytes.length cursor.bytes - cursor.offset =
      let end = cursor.offset + size
      in pure { bytes: Bytes.slice cursor.bytes cursor.offset end, rest: cursor { offset = end } }
  | otherwise = do
      buffer <- liftEffect (allocate size)
      let step { current, filled } = do
            let count = min (size - filled) (Bytes.length current.bytes - current.offset)
                end = current.offset + count
            when (count > 0) $
              liftEffect (copy buffer filled (Bytes.slice current.bytes current.offset end))
            if filled + count == size then pure (Done { bytes: buffer, rest: current { offset = end } })
            else next reader >>= case _ of
              Nothing -> throwError (error "Truncated Connect stream")
              Just chunk -> pure (Loop { current: chunk, filled: filled + count })
      tailRecM step { current: cursor, filled: 0 }

-- Reject oversized lengths before multiplying the high byte into a signed Int.
header :: Uint8Array -> Aff { final :: Boolean, size :: Int }
header bytes = do
  let byte i = hush (Bytes.index bytes i)
  case byte 0, byte 1, byte 2, byte 3, byte 4 of
    Just flags, Just a, Just b, Just c, Just d -> do
      unless (flags == 0 || flags == 2) $ throwError (error "Unsupported Connect envelope flags")
      when (a >= 4) $ throwError (error "Connect envelope must be smaller than 64 MiB")
      pure { final: flags == 2, size: ((a * 256 + b) * 256 + c) * 256 + d }
    _, _, _, _, _ -> throwError (error "Missing Connect envelope header")

consume :: Response -> (Uint8Array -> Aff Unit) -> Aff String
consume response onMessage = bracket (liftEffect (getReader response)) close \reader ->
  tailRecM (step reader) { bytes: Bytes.fromArray [], offset: 0 }
  where
  close reader = do
    _ <- try (toAffE (cancel reader))
    liftEffect (release reader)
  step reader cursor = do
    prefix <- takeBytes reader 5 cursor
    { final, size } <- header prefix.bytes
    { bytes, rest } <- takeBytes reader size prefix.rest
    if final then do
      let invalid = error "Data after Connect end stream"
      when (rest.offset /= Bytes.length rest.bytes) (throwError invalid)
      next reader >>= case _ of
        Just _ -> throwError invalid
        Nothing -> case decodeUtf8 (Bytes.unwrap bytes) of
          Left err -> throwError err
          Right text -> pure (Done text)
    else onMessage bytes $> Loop rest
