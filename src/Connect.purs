module Connect
  ( Method, ServerStreamMethod(..), Detail, Failure, Result, failure, withDetail, findDetail
  ) where

import Prelude
import Data.Array (find, snoc)
import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Data.Nullable (toMaybe)
import Proto.Base64 as Base64
import Proto.Message (Message)

type Method a b = { path :: String, input :: Message a, output :: Message b }
newtype ServerStreamMethod a b = ServerStreamMethod (Method a b)
type Detail = { type :: String, value :: String }
type Failure = { status :: Int, code :: String, message :: String, details :: Array Detail }
type Result a = Either Failure a

failure :: Int -> String -> String -> Failure
failure status code message = { status, code, message, details: [] }

-- Connect uses the fully qualified protobuf message name and unpadded Base64.
withDetail :: forall a. String -> Message a -> a -> Failure -> Failure
withDetail name codec value err = case toMaybe (codec.encode value) of
  Just bytes -> err { details = snoc err.details { type: name, value: Base64.encodeUnpadded bytes } }
  Nothing -> failure 500 "internal" "Unable to encode error details"

findDetail :: forall a. String -> Message a -> Failure -> Maybe a
findDetail name codec err = do
  detail <- find (\item -> item.type == name) err.details
  Base64.decode detail.value >>= toMaybe <<< codec.decode
