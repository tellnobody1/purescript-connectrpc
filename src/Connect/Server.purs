module Connect.Server (unary, timeoutMillis, success, reject) where

import Prelude
import Connect (Detail, Failure, Method, Result, failure)
import Connect.Http (Request, Response, mediaType, readHeader)
import Control.Alt ((<|>))
import Control.Promise (Promise, toAffE)
import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number as Number
import Data.String (toLower)
import Data.String.CodeUnits (length, toCharArray)
import Data.Foldable (all)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), catchError, delay, parallel, sequential)
import Effect.Class (liftEffect)
import Proto.Message (encode)
import Proto.Uint8Array (Uint8Array, fromArrayBuffer)

foreign import arrayBuffer :: Request -> Effect (Promise ArrayBuffer)
foreign import binaryResponse :: Uint8Array -> { headers :: { "Content-Type" :: String, "Cache-Control" :: String } } -> Effect Response
foreign import errorResponse :: { code :: String, message :: String, details :: Array Detail } ->
  { status :: Int, headers :: { "Cache-Control" :: String } } -> Effect Response

success :: Uint8Array -> Effect Response
success bytes = binaryResponse bytes
  { headers: { "Content-Type": "application/proto", "Cache-Control": "private, no-store" } }

reject :: Failure -> Aff Response
reject { status, code, message, details } = liftEffect $ errorResponse { code, message, details }
  { status, headers: { "Cache-Control": "private, no-store" } }

-- Clamp to the largest delay supported by the platform timer.
timeoutMillis :: String -> Maybe Number
timeoutMillis raw
  | length raw >= 1 && length raw <= 10 && all (between '0' '9') (toCharArray raw) =
      min 2147483647.0 <$> Number.fromString raw
  | otherwise = Nothing

-- Authorization runs inside the deadline and before consuming the request.
unary :: forall a b context.
  Method a b -> (String -> String -> Failure) -> Aff (Result context) ->
  (context -> a -> Aff (Result b)) -> Request -> Aff Response
unary method invalidField authorize run request = do
  let optional name = toMaybe <$> readHeader request name
      header name = fromMaybe "" <$> optional name
  headers <- liftEffect do
    timeout <- optional "connect-timeout-ms"
    mime <- header "content-type"
    encoding <- header "content-encoding"
    version <- header "connect-protocol-version"
    pure { timeout, mime, encoding, version }
  let dispatch = authorize >>= case _ of
        Left err -> reject err
        Right context
          | mediaType headers.mime /= "application/proto" ->
              reject (failure 415 "unimplemented" "Expected application/proto")
          | headers.version /= "1" -> reject invalid
          | headers.encoding /= "" && toLower headers.encoding /= "identity" ->
              reject (failure 501 "unimplemented" "Supported content encoding: identity")
          | otherwise -> do
              bytes <- fromArrayBuffer <$> toAffE (arrayBuffer request)
              case toMaybe (method.input.decode bytes) of
                Nothing -> reject (invalidField (method.input.invalidPath bytes) "Invalid protobuf request")
                Just input -> run context input >>= case _ of
                  Left err -> reject err
                  Right output -> encode method.output output >>= liftEffect <<< success
      safe = catchError dispatch (const (reject (failure 500 "internal" "Unable to complete request")))
  case headers.timeout of
    Nothing -> safe
    Just raw -> case timeoutMillis raw of
      Nothing -> reject invalid
      Just 0.0 -> deadline
      Just timeout -> sequential (parallel safe <|> parallel (delay (Milliseconds timeout) *> deadline))
  where
  invalid = invalidField "" "Invalid request"
  deadline = reject (failure 504 "deadline_exceeded" "Deadline exceeded")
