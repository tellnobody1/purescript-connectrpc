"use strict"

import assert from "node:assert/strict"
import test from "node:test"
import { connect, methodsOf } from "./index.mjs"

const method = {
  parent: { typeName: "example.Search" },
  name: "Query", localName: "query", methodKind: "unary",
  input: { name: "Request" }, output: { name: "Reply" },
}

function generate(...methods) {
  const schema = { services: methods.map(m => ({ methods: [m] })) }
  assert.deepEqual(methodsOf(schema), methods)
  const imports = []
  const lines = []
  connect(schema, { use: (...args) => imports.push(args), name: m => "Search" + m.name, lines })
  return { imports, lines }
}

test("uses the schema's message names and the fully qualified unary path", () => {
  assert.deepEqual(generate(method), {
    imports: [["Connect", "Method"]],
    lines: [
      "query :: Method SearchRequest SearchReply",
      'query = { path: "/example.Search/Query", input: msgSearchRequest, output: msgSearchReply }',
      "",
    ],
  })
  assert.deepEqual(generate(), { imports: [], lines: [] })
})

test("generates a distinct type for server-streaming methods", () => {
  assert.deepEqual(generate({ ...method, methodKind: "server_streaming" }), {
    imports: [["Connect", "ServerStreamMethod(..)"]],
    lines: [
      "query :: ServerStreamMethod SearchRequest SearchReply",
      'query = ServerStreamMethod { path: "/example.Search/Query", input: msgSearchRequest, output: msgSearchReply }',
      "",
    ],
  })
})

test("rejects client streaming and conflicting method bindings", () => {
  for (const methodKind of ["client_streaming", "bidi_streaming"])
    assert.throws(() => generate({ ...method, methodKind }), /Unsupported RPC kind/)
  assert.throws(() => generate(method, { ...method, parent: { typeName: "example.Other" } }), /Duplicate method/)
})
