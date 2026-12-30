module Connect.Client (Options, defaultOptions, call, serverStream) where

import Prelude
import Connect (Failure, Method, ServerStreamMethod(..), Result, failure)
import Connect.Envelope as Envelope
import Connect.Http (Response, contentType, mediaType, readText, withRequest, status)
import Control.Promise (Promise, toAffE)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (decodeJson, fromJsonString)
import Data.Array (mapMaybe)
import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Effect (Effect)
import Effect.Aff (Aff, catchError, error, throwError)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Proto.Message (Message, encode)
import Proto.Uint8Array (Uint8Array, fromArrayBuffer)

type Options =
  { baseUrl :: String
  , headers :: Object String
  , timeout :: Int
  , onStatus :: Int -> Effect Unit
  }

defaultOptions :: Options
defaultOptions = { baseUrl: "", headers: Object.empty, timeout: 0, onStatus: const (pure unit) }

foreign import arrayBuffer :: Response -> Effect (Promise ArrayBuffer)

type ErrorBody = { code :: String, message :: Maybe String, details :: Maybe (Array Json) }

-- Host and proxy failures may not have a Connect error body.
readFailure :: Int -> Response -> Aff Failure
readFailure httpStatus response = catchError read (const (pure unknown))
  where
  unknown = failure httpStatus "unknown" ""
  read = do
    text <- readText response
    pure case fromJsonString text of
      Left _ -> unknown
      Right body -> toFailure httpStatus body

toFailure :: Int -> ErrorBody -> Failure
toFailure httpStatus body =
  { status: httpStatus, code: body.code, message: fromMaybe "" body.message
  , details: mapMaybe (hush <<< decodeJson) (fromMaybe [] body.details) }

post :: forall a. Options -> String -> String -> Uint8Array -> (Response -> Aff (Result a)) -> Aff (Result a)
post options path mime body consume = do
  let base = Object.union
        (Object.fromHomogeneous { "Content-Type": mime, "Connect-Protocol-Version": "1" })
        options.headers
      headers = if options.timeout == 0 then base else Object.insert "Connect-Timeout-Ms" (show options.timeout) base
      init = { method: "POST", mode: "same-origin", cache: "no-store", redirect: "error", headers, body }
  withRequest (options.baseUrl <> path) init options.timeout \response -> do
    code <- liftEffect (status response)
    liftEffect (options.onStatus code)
    if code /= 200 then Left <$> readFailure code response
    else do
      actual <- liftEffect (contentType response)
      unless ((mediaType <$> toMaybe actual) == Just mime) $
        throwError (error "Expected a binary Connect response")
      consume response

decode :: forall a. Message a -> Uint8Array -> Aff a
decode codec bytes = case toMaybe (codec.decode bytes) of
  Nothing -> throwError (error "Invalid protobuf response")
  Just value -> pure value

call :: forall a b. Options -> Method a b -> a -> Aff (Result b)
call options method input = do
  body <- encode method.input input
  post options method.path "application/proto" body \response -> do
    bytes <- fromArrayBuffer <$> toAffE (arrayBuffer response)
    Right <$> decode method.output bytes

-- Deliver messages sequentially. The final JSON envelope carries the RPC outcome,
-- even when the HTTP status was 200 and earlier messages were successful.
serverStream :: forall a b. Options -> ServerStreamMethod a b -> a -> (b -> Aff Unit) -> Aff (Result Unit)
serverStream options (ServerStreamMethod method) input onMessage = do
  body <- Envelope.frame <$> encode method.input input
  post options method.path "application/connect+proto" body \response -> do
    text <- Envelope.consume response (decode method.output >=> onMessage)
    case fromJsonString text of
      Left _ -> throwError (error "Invalid Connect end stream")
      Right (end :: { error :: Maybe ErrorBody }) -> pure case end.error of
        Nothing -> Right unit
        Just err -> Left (toFailure 200 err)
