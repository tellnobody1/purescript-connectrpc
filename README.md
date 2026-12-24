# purescript-connectrpc

Unary Connect RPC over the Fetch API for PureScript. Requests and successful responses use binary protobuf. Failures carry an HTTP status, a Connect code, a message and optional typed protobuf details. The server supports identity encoding. Streaming, compression and JSON message codecs are outside this package's scope.

## Install from GitHub

Add both packages to `spago.yaml`. Replace the Connect ref with a full commit SHA and use the protobuf revision from that commit's [spago.yaml](spago.yaml).

```yaml
package:
  dependencies:
    - connectrpc
    - protobuf
workspace:
  extraPackages:
    connectrpc:
      git: https://github.com/zero-deps/purescript-connectrpc.git
      ref: <commit-sha>
    protobuf:
      git: https://github.com/zero-deps/purescript-protobuf.git
      ref: f590f5c4f0b24aaee62804de81808a8da0ed1d2d
```

## Call and serve a method

A `Method` holds a fully qualified path and two `Proto.Message` codecs. This example uses the same message in both directions.

```purescript
import Prelude
import Connect (Method, Result, failure)
import Connect.Client (call, defaultOptions)
import Connect.Http (Request, Response)
import Connect.Server (unary)
import Data.Either (Either(..))
import Effect.Aff (Aff)
import Proto.Message (Message, field, message, required, string)

type Text = { text :: String }

codec :: Message Text
codec = message $ (\text -> { text }) <$> field "text" _.text (required 1 string)

echo :: Method Text Text
echo = { path: "/example.Chat/Echo", input: codec, output: codec }

send :: Text -> Aff (Result Text)
send = call (defaultOptions { timeout = 15000 }) echo

serve :: Request -> Aff Response
serve = unary echo (\_ reason -> failure 400 "invalid_argument" reason)
  (pure (Right unit)) (\_ input -> pure (Right input))
```

Route POST requests for `echo.path` to `serve`. The second argument to `unary` maps a field path and description to a failure. The third authorizes the request before the server reads the body. Its successful value becomes the handler's first argument. The deadline includes authorization. Use `withDetail` and `findDetail` with a fully qualified protobuf type name and its codec to send and read typed errors.

The client defaults to the current origin, no timeout and no additional headers. Set `baseUrl` without a trailing slash, `headers`, `timeout` in milliseconds or an `onStatus` effect. Browser requests use same-origin mode and reject redirects. HTTP failures return `Left` even if the host sends no Connect body. Transport and decoding errors fail in `Aff`.

## Generate bindings

Use [purescript-protobuf](https://github.com/zero-deps/purescript-protobuf) to read an Edition 2026 descriptor set and pass the `connect` extension as its service generator. With Bun and `@bufbuild/protobuf` installed, import these files from the pinned Spago package directories.

```js
import { readSchema, generate } from "./protobuf/codegen/index.mjs"
import { connect } from "./connectrpc/codegen/index.mjs"

const { schema } = readSchema("chat.pb", "chat.proto")
const source = generate(schema, { moduleName: "Example.Chat", service: connect })
```

Each method generates a binding named after the RPC in lower camel case. Streaming and duplicate method names are rejected. The optional `codegen/interop.mjs` test helpers use `@connectrpc/connect` and `@connectrpc/connect-web` in the consuming project's test environment to check a running server against the original descriptor.

## Build and test

With PureScript 0.15.17, Spago 1.0.6 and Bun 1.5.0 on your PATH, run `make test`. The tests use real Fetch request and response objects in memory.
