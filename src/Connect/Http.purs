module Connect.Http
  ( Request, Response, request, readHeader, status, readText, contentType, mediaType
  ) where

import Prelude
import Control.Promise (Promise, toAffE)
import Data.Array (head)
import Data.Maybe (fromMaybe)
import Data.Nullable (Nullable)
import Data.String (Pattern(..), split, toLower, trim)
import Effect (Effect)
import Effect.AbortController as Abort
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Prim.Row (class Lacks)
import Record (insert)
import Type.Proxy (Proxy(..))

foreign import data Request :: Type
foreign import data Response :: Type
foreign import readHeader :: Request -> String -> Effect (Nullable String)
foreign import fetchImpl :: forall r. String -> Record r -> Effect (Promise Response)
foreign import contentType :: Response -> Effect (Nullable String)
foreign import status :: Response -> Effect Int
foreign import textImpl :: Response -> Effect (Promise String)

request :: forall r. Lacks "signal" r => String -> Record r -> Int -> Aff Response
request url options 0 = toAffE (fetchImpl url options)
request url options timeout = do
  signal <- liftEffect (Abort.newDelay timeout)
  toAffE (fetchImpl url (insert (Proxy :: Proxy "signal") signal options))

readText :: Response -> Aff String
readText = toAffE <<< textImpl

mediaType :: String -> String
mediaType = toLower <<< trim <<< fromMaybe "" <<< head <<< split (Pattern ";")
