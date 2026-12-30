module Test.Main (main) where

import Prelude
import Connect (Failure, Method, ServerStreamMethod(..), failure, findDetail, withDetail)
import Connect.Client (call, defaultOptions, serverStream)
import Connect.Http (Request, Response, contentType, readHeader, status)
import Connect.Server (success, timeoutMillis, unary)
import Control.Promise (Promise, fromAff, toAffE)
import Data.Array (snoc)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Nullable (notNull)
import Effect (Effect)
import Effect.Aff (message) as Aff
import Effect.Aff (Aff, Milliseconds(..), attempt, bracket, delay, error, forkAff, killFiber, throwError)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn2, mkEffectFn2)
import Foreign.Object (Object)
import Foreign.Object as Object
import Proto.Message (Message, field, message, required, string)
import Proto.Uint8Array (Uint8Array, fromArray)
import Proto.Uint8Array as Bytes
import Proto.Utf8 as Utf8
import Test.Spec (describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

type Init = { method :: String, headers :: Object String, body :: Uint8Array }
type Fetch = EffectFn2 String Init (Promise Response)

foreign import data Controller :: Type
foreign import streamResponse :: (Controller -> Effect Unit) -> Effect Response
foreign import enqueue :: Controller -> Uint8Array -> Effect Unit
foreign import close :: Controller -> Effect Unit
foreign import bytes :: Request -> Effect (Promise Uint8Array)
foreign import aborted :: Request -> Effect Boolean
foreign import locked :: Response -> Effect Boolean
foreign import getFetch :: Effect Fetch
foreign import setFetch :: Fetch -> Effect Unit
foreign import newRequest :: String -> Init -> Effect Request
foreign import bodyUsed :: Request -> Effect Boolean
foreign import hostResponse :: Int -> Effect Response
foreign import setResponseHeader :: Response -> String -> String -> Effect Unit

baseUrl :: String
baseUrl = "https://example.test"

type Text = { text :: String }

codec :: Message Text
codec = message $ (\text -> { text }) <$> field "text" _.text (required 1 string)

echo :: Method Text Text
echo = { path: "/example.Chat/Echo", input: codec, output: codec }

invalid :: String -> String -> Failure
invalid path description = withDetail "example.Field" codec { text: path }
  (failure 400 "invalid_argument" description)

-- Keep the real Fetch request and response objects on both sides.
withServer :: (Request -> Aff Response) -> Aff Unit -> Aff Unit
withServer handle run = bracket (liftEffect getFetch) (liftEffect <<< setFetch) \_ -> do
  liftEffect $ setFetch $ mkEffectFn2 \url init -> fromAff do
    url `shouldEqual` (baseUrl <> echo.path)
    init.method `shouldEqual` "POST"
    Object.lookup "X-Test" init.headers `shouldEqual` Just "client"
    Object.lookup "Connect-Timeout-Ms" init.headers `shouldEqual` Just "15000"
    liftEffect (newRequest url init) >>= handle
  run

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] $ describe "Connect" do
  let options = defaultOptions
        { baseUrl = baseUrl, timeout = 15000, headers = Object.singleton "X-Test" "client" }
      serve = unary echo invalid (pure (Right unit))
      post fields = liftEffect $ newRequest (baseUrl <> echo.path)
        { method: "POST", headers: fields, body: fromArray [] }
      headers = Object.fromHomogeneous { "Content-Type": "application/proto", "Connect-Protocol-Version": "1" }
      expectStatus expected response = liftEffect (status response) >>= shouldEqual expected

  it "round trips a binary request through the client and server" do
    let input = { text: "Привіт" }
    withServer (serve (\_ -> pure <<< Right)) do
      result <- call options echo input
      result `shouldEqual` Right input

  it "transports typed error details as unpadded Base64" do
    let err = invalid "id" "Missing ID"
    withServer (serve (\_ _ -> pure (Left err))) do
      result <- call options echo { text: "" }
      case result of
        Right _ -> fail "Expected an error"
        Left actual -> do
          actual `shouldEqual` err
          actual.details `shouldEqual` [ { type: "example.Field", value: "CgJpZA" } ]
          findDetail "example.Field" codec actual `shouldEqual` Just { text: "id" }
          findDetail "example.Other" codec actual `shouldEqual` Nothing

  it "preserves HTTP status when a host sends a non-Connect error" do
    withServer (const (liftEffect (hostResponse 401))) do
      result <- call options echo { text: "" }
      result `shouldEqual` Left (failure 401 "unknown" "")

  it "rejects incorrect content types and malformed success messages" do
    let check response reason = withServer (const (liftEffect response)) do
          result <- attempt (call options echo { text: "" })
          case result of
            Right _ -> fail "Expected a protocol error"
            Left err -> Aff.message err `shouldEqual` reason
    check (hostResponse 200) "Expected a binary Connect response"
    check (success (fromArray [])) "Invalid protobuf response"

  it "reads the response content type when the effect runs" do
    response <- liftEffect (hostResponse 200)
    let readType = liftEffect (contentType response)
    liftEffect (setResponseHeader response "Content-Type" "text/plain")
    readType >>= shouldEqual (notNull "text/plain")
    liftEffect (setResponseHeader response "Content-Type" "application/proto")
    readType >>= shouldEqual (notNull "application/proto")

  it "authorizes before reading or decoding a body" do
    request <- post headers
    let denied = pure (Left (failure 401 "unauthenticated" "Sign in"))
    unary echo invalid denied (\_ _ -> throwError (error "Reached handler")) request >>= expectStatus 401
    liftEffect (bodyUsed request) >>= shouldEqual false

  it "rejects unsupported protocol, encoding and deadline headers before reading" do
    let check name value expected = do
          request <- post (Object.insert name value headers)
          serve (\_ _ -> throwError (error "Reached handler")) request >>= expectStatus expected
          liftEffect (bodyUsed request) >>= shouldEqual false
    check "Connect-Protocol-Version" "2" 400
    check "Content-Type" "text/plain" 415
    check "Content-Encoding" "gzip" 501
    check "Connect-Timeout-Ms" "-1" 400
    check "Connect-Timeout-Ms" "0" 504

  it "uses the invalid field callback when a required field is absent" do
    request <- post headers
    let reject path reason = if path == "text" then invalid path reason else failure 500 "internal" "Wrong path"
    unary echo reject (pure (Right unit)) (\_ _ -> throwError (error "Reached handler")) request >>= expectStatus 400
    liftEffect (bodyUsed request) >>= shouldEqual true

  it "runs authorization within the deadline" do
    request <- post (Object.insert "Connect-Timeout-Ms" "5" headers)
    let authorize = delay (Milliseconds 500.0) $> Right unit
    unary echo invalid authorize (\_ -> pure <<< Right) request >>= expectStatus 504
    liftEffect (bodyUsed request) >>= shouldEqual false

  it "validates deadlines and clamps the timer delay" do
    timeoutMillis "0" `shouldEqual` Just 0.0
    timeoutMillis "000015000" `shouldEqual` Just 15000.0
    timeoutMillis "9999999999" `shouldEqual` Just 2147483647.0
    for_ [ "", "-1", "1e3", "1.5", "12345678901" ] \raw -> timeoutMillis raw `shouldEqual` Nothing

  describe "server streaming" do
    let watch = serverStream options (ServerStreamMethod echo) { text: "a" }
        response chunks = liftEffect $ streamResponse \c -> do
          for_ chunks (enqueue c <<< fromArray)
          close c
        a = [ 0, 0, 0, 0, 3, 10, 1, 97 ]
        b = [ 0, 0, 0, 0, 3, 10, 1, 98 ]
        end = [ 2, 0, 0, 0, 2, 123, 125 ]
        unexpected _ = fail "Unexpected message"

    it "frames one request and decodes split and coalesced messages in order" do
      let serveStream request = do
            liftEffect (readHeader request "content-type") >>= shouldEqual (notNull "application/connect+proto")
            liftEffect (readHeader request "connect-protocol-version") >>= shouldEqual (notNull "1")
            body <- toAffE (bytes request)
            (body == fromArray a) `shouldEqual` true
            response [ [ 0 ], [], [ 0, 0 ], [ 0, 3, 10 ], [ 1 ], [ 97 ] <> b <> end ]
      withServer serveStream do
        values <- liftEffect (Ref.new [])
        watch (\value -> liftEffect (Ref.modify_ (flip snoc value.text) values)) >>= shouldEqual (Right unit)
        liftEffect (Ref.read values) >>= shouldEqual [ "a", "b" ]

    it "accepts an empty stream" do
      withServer (const (response [ end ])) do
        watch unexpected >>= shouldEqual (Right unit)

    it "preserves the status of HTTP errors" do
      withServer (const (liftEffect (hostResponse 503))) do
        watch unexpected >>= shouldEqual (Left (failure 503 "unknown" ""))

    it "reports an RPC error after delivering messages" do
      let text = """{"error":{"code":"unavailable","message":"retry","details":[{"type":"example.Field","value":"CgJpZA"}]}}"""
          size = Utf8.numOfBytes text
          err = Bytes.concatAll [ fromArray [ 2, 0, 0, 0, size ], Utf8.toUint8Array text size ]
          serveStream _ = liftEffect $ streamResponse \c -> do
            enqueue c (fromArray a)
            enqueue c err
            close c
          expected = withDetail "example.Field" codec { text: "id" } (failure 200 "unavailable" "retry")
      withServer serveStream do
        watch (\value -> value.text `shouldEqual` "a") >>= shouldEqual (Left expected)

    it "rejects invalid flags, size, truncation, malformed payloads and trailing data" do
      let check chunks reason = withServer (const (response chunks)) do
            attempt (watch (const (pure unit))) >>= case _ of
              Right _ -> fail "Expected the stream to fail"
              Left err -> Aff.message err `shouldEqual` reason
      check [ [ 1, 0, 0, 0, 0 ] ] "Unsupported Connect envelope flags"
      check [ [ 8, 0, 0, 0, 0 ] ] "Unsupported Connect envelope flags"
      check [ [ 0, 255, 0, 0, 0 ] ] "Connect envelope must be smaller than 64 MiB"
      check [ [ 0, 0, 0 ] ] "Truncated Connect stream"
      check [ [ 0, 0, 0, 0, 3, 10 ] ] "Truncated Connect stream"
      check [ a ] "Truncated Connect stream"
      check [ [ 0, 0, 0, 0, 0 ] <> end ] "Invalid protobuf response"
      check [ [ 2, 0, 0, 0, 1, 123 ] ] "Invalid Connect end stream"
      check [ end <> a ] "Data after Connect end stream"
      check [ end, a ] "Data after Connect end stream"

    it "delivers before EOF and aborts the request on fiber cancellation" do
      pending <- liftEffect (Ref.new Nothing)
      received <- liftEffect (Ref.new false)
      let serveStream request = do
            open <- liftEffect (streamResponse (\c -> enqueue c (fromArray a)))
            liftEffect (Ref.write (Just { request, open }) pending)
            pure open
      withServer serveStream do
        fiber <- forkAff (watch (\_ -> liftEffect (Ref.write true received)))
        delay (Milliseconds 20.0)
        killFiber (error "Stopped watching") fiber
        liftEffect (Ref.read received) >>= shouldEqual true
        liftEffect (Ref.read pending) >>= case _ of
          Nothing -> fail "Expected an active request"
          Just { request, open } -> do
            liftEffect (aborted request) >>= shouldEqual true
            liftEffect (locked open) >>= shouldEqual false
