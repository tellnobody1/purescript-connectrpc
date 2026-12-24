module Connect.Client (Options, defaultOptions, call) where

import Prelude
import Connect (Failure, Method, Result, failure)
import Connect.Http (Response, contentType, mediaType, readText, request, status)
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
import Proto.Message (encode)
import Proto.Uint8Array (fromArrayBuffer)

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
      Right (body :: ErrorBody) ->
        { status: httpStatus, code: body.code, message: fromMaybe "" body.message
        , details: mapMaybe (hush <<< decodeJson) (fromMaybe [] body.details) }

call :: forall a b. Options -> Method a b -> a -> Aff (Result b)
call options method input = do
  let base = Object.union
        (Object.fromHomogeneous { "Content-Type": "application/proto", "Connect-Protocol-Version": "1" })
        options.headers
      headers = if options.timeout == 0 then base else Object.insert "Connect-Timeout-Ms" (show options.timeout) base
  body <- encode method.input input
  response <- request (options.baseUrl <> method.path)
    { method: "POST", mode: "same-origin", cache: "no-store", redirect: "error", headers, body }
    options.timeout
  code <- liftEffect (status response)
  liftEffect (options.onStatus code)
  if code /= 200 then Left <$> readFailure code response
  else do
    mime <- liftEffect (contentType response)
    unless ((mediaType <$> toMaybe mime) == Just "application/proto") $
      throwError (error "Expected a binary Connect response")
    bytes <- fromArrayBuffer <$> toAffE (arrayBuffer response)
    case toMaybe (method.output.decode bytes) of
      Nothing -> throwError (error "Invalid protobuf response")
      Just value -> pure (Right value)
